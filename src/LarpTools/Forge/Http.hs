{- | The one place requests to the forge are made, with req. Every API
request (a GET, or for a write a POST, PATCH, DELETE or file upload) goes
under the API root, carries the configured User-Agent and, when there is
one, the token (redacted from anything shown); keeps its distance from the
previous request; follows no redirect; and has its reply classified by
"LarpTools.Forge.Http.Status" before anything decodes it. Listings follow
@Link: rel="next"@ only within the API root and check the entries against
@x-total-count@. Only reads are retried.

Downloads ('download') are the other kind of request: a public URL, such
as a release asset's, fetched with the User-Agent and the same spacing but
never the token, following up to five redirects (asset hosts redirect to
storage elsewhere), each to an https URL (or a loopback one, for tests).
-}
module LarpTools.Forge.Http
    ( -- * Clients
      Client
    , ClientSettings (..)
    , Clock (..)
    , systemClock
    , newClient
    , clientHostId

      -- * Requests
    , Query
    , getOne
    , getPages
    , getText
    , postOne
    , patchOne
    , deleteOne
    , uploadOne
    , putFile
    , timeParam
    , nextStart
    , pageSize

      -- * Downloads
    , DownloadUrl
    , mkDownloadUrl
    , renderDownloadUrl
    , DownloadFailure (..)
    , describeDownloadFailure
    , download
    , maxRedirects
    ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, writeTVar)
import Control.Exception (IOException, try)
import Control.Monad (void, when)
import Control.Retry (RetryPolicyM (..), getRetryPolicyM)
import Data.Aeson (Value (..))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Functor ((<&>))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Effectful (Eff, IOE, liftIO, (:>))
import Network.HTTP.Req
    ( DELETE (..)
    , GET (..)
    , HttpConfig (..)
    , NoReqBody (..)
    , Option
    , PATCH (..)
    , POST (..)
    , PUT (..)
    , ReqBodyFile (..)
    , ReqBodyJson (..)
    , Url
    , defaultHttpConfig
    , header
    , lbsResponse
    , req
    , reqBodyMultipart
    , reqBr
    , responseBody
    , responseStatusCode
    , runReq
    , toVanillaResponse
    , useURI
    )
import Network.HTTP.Types (methodDelete, methodGet, methodPatch, methodPost, methodPut, statusCode)
import Text.URI (URI)

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE
import Network.HTTP.Client qualified as Http
import Network.HTTP.Client.MultipartFormData qualified as Multipart
import Network.HTTP.Req qualified as Req
import Text.URI qualified as URI

import LarpTools.Config.Token (Token, authorization)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http.Paging (Page (..), PageStep (..), decodePage, pageStep)
import LarpTools.Forge.Http.Retry (retryException, retryReply)
import LarpTools.Forge.Http.Status (Reply (..), classify, isChallenge)
import LarpTools.Forge.Http.Transport (transportOf, transportOfHttp)
import LarpTools.Forge.Transport (Transport, describeTransport)
import LarpTools.Forge.Types
    ( ApiPath
    , BaseUrl
    , HostId
    , HttpMethod (..)
    , UserAgent
    , apiPathSegments
    , baseUri
    , renderTimestamp
    , renderUserAgent
    )
import LarpTools.IOProblem (describeIOProblem, ioProblem)
import LarpTools.Log (Log, LogEvent (..), logEvent)


-- | What a client needs; build one with 'newClient'.
data ClientSettings = ClientSettings
    { hostId :: HostId
    , baseUrl :: BaseUrl
    , userAgent :: UserAgent
    , token :: Maybe Token
    -- ^ Without one, only public endpoints answer.
    , spacing :: NominalDiffTime
    -- ^ The least time between the starts of two requests.
    , clock :: Clock
    , retryPolicy :: RetryPolicyM IO
    -- ^ The waits between retries of a read ("LarpTools.Forge.Http.Retry").
    }


-- | Time as the client sees it, so tests can run spacing without waiting.
data Clock = Clock
    { now :: IO UTCTime
    , sleep :: NominalDiffTime -> IO ()
    }


-- | The wall clock and a real wait.
systemClock :: Clock
systemClock =
    Clock
        { now = getCurrentTime
        , sleep = \wait -> threadDelay $ ceiling $ wait * 1_000_000
        }


-- | A configured client and the time its next request may start.
data Client = Client
    { settings :: ClientSettings
    , apiRoot :: URI
    , nextSlot :: TVar (Maybe UTCTime)
    }


-- | A client with no request made yet.
newClient :: ClientSettings -> IO Client
newClient settings = do
    nextSlot <- newTVarIO Nothing
    pure Client {settings, apiRoot = apiRootOf settings.baseUrl, nextSlot}


-- | The host the client talks to, for error messages.
clientHostId :: Client -> HostId
clientHostId client = client.settings.hostId


-- | Query parameters, as name and value.
type Query = [(Text, Text)]


-- | One object from a path.
getOne
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Query
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure a)
getOne client path query decode = do
    fetched <- fetch client Get path $ requestUri client path query
    pure $ fetched >>= decodeWith path decode . (.body)


-- | A plain-text reply, such as a pull request's @.diff@; bytes that are
-- not UTF-8 become U+FFFD.
getText
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Eff es (Either ApiFailure Text)
getText client path =
    fmap (TE.decodeUtf8With TE.lenientDecode . LBS.toStrict . (.body))
        <$> fetch client Get path (requestUri client path [])


-- | POST a JSON body and decode the reply. Never retried: a write that
-- timed out may have happened, and sending it again could post twice.
postOne
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Value
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure a)
postOne client path body = writeOne client (Post body) path []


-- | PATCH a JSON body and decode the reply. Never retried.
patchOne
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Value
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure a)
patchOne client path body = writeOne client (Patch body) path []


-- | DELETE a path; the reply's body is not read. Never retried.
deleteOne
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Eff es (Either ApiFailure ())
deleteOne client path = void <$> fetch client Delete path (requestUri client path [])


-- | POST a file as the multipart field @attachment@, named as given (the
-- forge's release-asset upload), and decode the reply. The file streams
-- from disk. Never retried.
uploadOne
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Query
    -> Text
    -- ^ The file name the forge records.
    -> FilePath
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure a)
uploadOne client path query name file = writeOne client (Upload name file) path query


-- | PUT a file's bytes as the request body (the package registry's
-- upload, under @/api/packages@), streamed from disk; the reply's body is
-- not read. Never retried.
putFile
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> FilePath
    -> Eff es (Either ApiFailure ())
putFile client path file = void <$> fetch client (Put file) path (requestUri client path [])


-- | Send a write and decode its reply.
writeOne
    :: (IOE :> es, Log :> es)
    => Client
    -> Outgoing
    -> ApiPath
    -> Query
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure a)
writeOne client outgoing path query decode = do
    fetched <- fetch client outgoing path $ requestUri client path query
    pure $ fetched >>= decodeWith path decode . (.body)


-- | A time as a query value: RFC 3339 in UTC, whole seconds.
timeParam :: UTCTime -> Text
timeParam = renderTimestamp


-- | Every entry of a paged listing, in order. @null@ entries, which the
-- forge sometimes sends, are skipped and counted in a log event; a page
-- that is @null@ itself has no entries.
getPages
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Query
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure [a])
getPages client path query decode = go (1 :: Int) [] firstUri [] 0 0
  where
    firstUri =
        requestUri client path $
            query <> [("limit", T.pack $ show pageSize), ("page", "1")]
    go page fetched uri acc received nulls =
        fetch client Get path uri >>= \case
            Left failure -> pure $ Left failure
            Right reply -> case decodePage path decode reply.body of
                Left failure -> pure $ Left failure
                Right p -> do
                    logEvent $ PageFetched path page p.slots
                    let received' = received + p.slots
                        nulls' = nulls + p.nulls
                    case pageStep client.apiRoot (uri : fetched) p.slots received' reply.headers of
                        Left problem -> pure $ Left $ PagingBroken path problem
                        Right (NextPage next) -> go (page + 1) (uri : fetched) next (acc <> p.entries) received' nulls'
                        Right LastPage -> do
                            when (nulls' > 0) $ logEvent $ NullsSkipped path nulls'
                            pure $ Right $ acc <> p.entries


-- | Entries per page: Forgejo's maximum.
pageSize :: Int
pageSize = 50


-- | A request's method, with the body a write sends.
data Outgoing
    = Get
    | Post Value
    | Patch Value
    | Delete
    | -- | A file as the multipart field @attachment@, with the name the
      -- forge records.
      Upload Text FilePath
    | -- | A file's bytes as the body.
      Put FilePath


-- | Wait for the client's turn, send the request, and classify the reply.
fetch
    :: (IOE :> es, Log :> es)
    => Client
    -> Outgoing
    -> ApiPath
    -> URI
    -> Eff es (Either ApiFailure Reply)
fetch client outgoing path uri = do
    waitTurn client
    logEvent $ RequestSent (methodOf outgoing) path
    retries <- liftIO $ newIORef (0 :: Int)
    result <- liftIO $ try $ send client (countRetries retries) outgoing uri
    retried <- liftIO $ readIORef retries
    when (retried > 0) $ logEvent $ Retried path retried
    pure $ case result of
        Left (e :: Req.HttpException) -> Left $ Network path $ transportOf (hostOfUri $ baseUri client.settings.baseUrl) e
        Right reply -> maybe (Right reply) Left $ classify client.settings.hostId path reply
  where
    countRetries ref =
        RetryPolicyM $ \status -> do
            delay <- getRetryPolicyM client.settings.retryPolicy status
            when (isJust delay) $ modifyIORef' ref (+ 1)
            pure delay


-- | Reserve the next start time, at least 'spacing' after the previous
-- one, and sleep until it.
waitTurn :: (IOE :> es, Log :> es) => Client -> Eff es ()
waitTurn client = do
    let clock = client.settings.clock
    now <- liftIO clock.now
    slot <- liftIO $ atomically $ do
        previous <- readTVar client.nextSlot
        let start = nextStart client.settings.spacing now previous
        writeTVar client.nextSlot $ Just start
        pure start
    let wait = diffUTCTime slot now
    when (wait > 0) $ do
        liftIO $ clock.sleep wait
        logEvent $ Spaced wait


-- | When a request may start: now, or the spacing after the previous
-- start if that is later.
nextStart :: NominalDiffTime -> UTCTime -> Maybe UTCTime -> UTCTime
nextStart spacing now = maybe now (max now . addUTCTime spacing)


-- | The log's name for a request's method.
methodOf :: Outgoing -> HttpMethod
methodOf = \case
    Get -> HttpGet
    Post _ -> HttpPost
    Patch _ -> HttpPatch
    Delete -> HttpDelete
    Upload _ _ -> HttpPost
    Put _ -> HttpPut


-- | One request, retried by the retry judges (which retry reads only),
-- with no redirect followed and every status returned for 'classify' to
-- judge.
send :: Client -> RetryPolicyM IO -> Outgoing -> URI -> IO Reply
send client policy outgoing uri = case useURI uri of
    Just (Left (url, opts)) -> sendTo url opts
    Just (Right (url, opts)) -> sendTo url opts
    -- Only URIs from 'requestUri' and checked next links reach here.
    Nothing -> ioError $ userError $ "not an http(s) URL: " <> T.unpack (URI.render uri)
  where
    sendTo :: Url scheme -> Option scheme -> IO Reply
    sendTo url opts = do
        response <- runReq config $ case outgoing of
            Get -> req GET url NoReqBody lbsResponse $ opts <> headers
            Post body -> req POST url (ReqBodyJson body) lbsResponse $ opts <> headers
            Patch body -> req PATCH url (ReqBodyJson body) lbsResponse $ opts <> headers
            Delete -> req DELETE url NoReqBody lbsResponse $ opts <> headers
            Upload name file -> do
                multipart <- reqBodyMultipart [(Multipart.partFileSource "attachment" file) {Multipart.partFilename = Just $ T.unpack name}]
                req POST url multipart lbsResponse $ opts <> headers
            Put file -> req PUT url (ReqBodyFile file) lbsResponse $ opts <> headers
        pure
            Reply
                { status = responseStatusCode response
                , headers = Http.responseHeaders $ toVanillaResponse response
                , body = responseBody response
                }
    method = case outgoing of
        Get -> methodGet
        Post _ -> methodPost
        Patch _ -> methodPatch
        Delete -> methodDelete
        Upload _ _ -> methodPost
        Put _ -> methodPut
    headers :: Option scheme
    headers =
        header "User-Agent" (TE.encodeUtf8 $ renderUserAgent client.settings.userAgent)
            <> header "Accept" "application/json"
            <> maybe mempty authorization client.settings.token
    config =
        defaultHttpConfig
            { httpConfigCheckResponse = \_ _ _ -> Nothing
            , httpConfigRedirectCount = 0
            , httpConfigRetryPolicy = policy
            , httpConfigRetryJudge = \_ response ->
                retryReply
                    method
                    (statusCode $ Http.responseStatus response)
                    (Http.responseHeaders response)
            , httpConfigRetryJudgeException = \_ e -> retryException method e
            }


-- | @<base>/api/v1@.
apiRootOf :: BaseUrl -> URI
apiRootOf base =
    (baseUri base) {URI.uriPath = Just (False, NE.fromList $ map piece ["api", "v1"])}


-- | The host, the path's segments from its root (@/api/v1@ or
-- @/api/packages@), and the query.
requestUri :: Client -> ApiPath -> Query -> URI
requestUri client path query =
    client.apiRoot
        { URI.uriPath = Just (False, NE.fromList $ map piece (apiPathSegments path))
        , URI.uriQuery = [URI.QueryParam (queryKey k) (queryValue v) | (k, v) <- query]
        }
  where
    queryKey = either (error . show) id . URI.mkQueryKey
    queryValue = either (error . show) id . URI.mkQueryValue


-- | A path segment; modern-uri escapes it when rendering, so no segment
-- text can change the path's shape.
piece :: Text -> URI.RText 'URI.PathPiece
piece = either (error . show) id . URI.mkPathPiece


-- | Decode a body with a parser; the failure names the path and aeson's
-- own path into the JSON.
decodeWith :: ApiPath -> (Value -> Parser a) -> LBS.ByteString -> Either ApiFailure a
decodeWith path decode body =
    first (Undecodable path) $ Aeson.eitherDecode body >>= parseEither decode


-- | Where a download may start or be redirected to: an https URL, or http
-- on a loopback host (a test server), with no user name or password in it.
newtype DownloadUrl = DownloadUrl URI
    deriving stock (Eq, Show)


-- | Check a URL for 'download'.
mkDownloadUrl :: Text -> Either Text DownloadUrl
mkDownloadUrl raw = either (const $ Left $ "not a URL: " <> raw) checkDownloadUri $ URI.mkURI raw


-- | The URL as text.
renderDownloadUrl :: DownloadUrl -> Text
renderDownloadUrl (DownloadUrl uri) = URI.render uri


checkDownloadUri :: URI -> Either Text DownloadUrl
checkDownloadUri uri = do
    scheme <- maybe (Left $ "no scheme in " <> raw) (Right . URI.unRText) $ URI.uriScheme uri
    auth <- either (const $ Left $ "no host in " <> raw) Right $ URI.uriAuthority uri
    let host = URI.unRText $ URI.authHost auth
        loopback = host `elem` ["localhost", "127.0.0.1"]
    case () of
        _
            | isJust (URI.authUserInfo auth) -> Left $ "a download URL must not carry a user or password: " <> raw
            | scheme == "https" || (scheme == "http" && loopback) -> Right $ DownloadUrl uri
            | otherwise -> Left $ "a download must use https: " <> raw
  where
    raw = URI.render uri


-- | Why a download gave no body.
data DownloadFailure
    = -- | A URL the download would not use (not https, say), with why.
      DownloadRefused Text
    | -- | The final answer's status, other than 200: the URL and the code.
      DownloadStatus Text Int
    | -- | Cloudflare answered with a challenge page.
      DownloadChallenged Text
    | -- | More than 'maxRedirects' redirects; the last URL.
      TooManyRedirects Text
    | -- | No answer: the URL and why.
      DownloadNetwork Text Transport
    | -- | The body arrived but could not be kept (a full disk, a body
      -- over its limit): the URL and why.
      DownloadUnkept Text Text
    deriving stock (Eq, Show)


-- | One line for a person.
describeDownloadFailure :: DownloadFailure -> Text
describeDownloadFailure = \case
    DownloadRefused why -> "download refused: " <> why
    DownloadStatus url code -> url <> ": HTTP " <> T.pack (show code)
    DownloadChallenged url ->
        url <> ": a Cloudflare challenge; ask the host's operator to exempt downloads (larp-tools will not imitate a browser)"
    TooManyRedirects url -> url <> ": more than " <> T.pack (show maxRedirects) <> " redirects"
    DownloadNetwork url transport -> url <> ": " <> describeTransport transport
    DownloadUnkept url why -> url <> ": " <> why


-- | How many redirects a download follows.
maxRedirects :: Int
maxRedirects = 5


-- | What one hop of a download came to.
data Hop a
    = Arrived a
    | MovedTo Text


-- | GET a URL with the User-Agent and never the token, following
-- redirects, and hand the final 200's body to the consumer as a chunk
-- reader (an empty chunk is the end). The consumer's own IO failures come
-- back as 'DownloadUnkept'. Each hop waits its turn like any request.
download
    :: forall es a
     . (IOE :> es, Log :> es)
    => Client
    -> DownloadUrl
    -> (IO BS.ByteString -> IO (Either Text a))
    -> Eff es (Either DownloadFailure a)
download client first' consume = go (0 :: Int) first'
  where
    go hops url@(DownloadUrl uri) = do
        waitTurn client
        logEvent $ DownloadSent $ withoutQuery uri
        result <- liftIO $ try $ try $ hop url
        case result of
            Left (e :: Req.HttpException) -> pure $ Left $ DownloadNetwork (URI.render uri) (transportOf (hostOfUri uri) e)
            Right (Left (e :: Http.HttpException)) -> pure $ Left $ DownloadNetwork (URI.render uri) (transportOfHttp (hostOfUri uri) e)
            Right (Right (Left failure)) -> pure $ Left failure
            Right (Right (Right (Arrived a))) -> pure $ Right a
            Right (Right (Right (MovedTo location)))
                | hops >= maxRedirects -> pure $ Left $ TooManyRedirects $ URI.render uri
                | otherwise -> case resolve uri location of
                    Left why -> pure $ Left $ DownloadRefused why
                    Right next -> go (hops + 1) next
    hop :: DownloadUrl -> IO (Either DownloadFailure (Hop a))
    hop (DownloadUrl uri) = case useURI uri of
        Just (Left (url, opts)) -> hopTo uri url opts
        Just (Right (url, opts)) -> hopTo uri url opts
        Nothing -> pure $ Left $ DownloadRefused $ "not an http(s) URL: " <> URI.render uri
    hopTo :: URI -> Url scheme -> Option scheme -> IO (Either DownloadFailure (Hop a))
    hopTo uri url opts =
        runReq config $ reqBr GET url NoReqBody (opts <> headers) $ \response -> do
            let code = statusCode $ Http.responseStatus response
                hdrs = Http.responseHeaders response
                reader = Http.responseBody response
                rendered = URI.render uri
            case () of
                _
                    | code == 200 ->
                        try (consume $ Http.brRead reader) <&> \case
                            Left (e :: IOException) -> Left $ DownloadUnkept rendered $ describeIOProblem (ioProblem e)
                            Right (Left why) -> Left $ DownloadUnkept rendered why
                            Right (Right a) -> Right $ Arrived a
                    | code `elem` [301, 302, 303, 307, 308]
                    , Just location <- lookup "Location" hdrs ->
                        pure $ Right $ MovedTo $ TE.decodeUtf8With TE.lenientDecode location
                    | otherwise -> do
                        start <- Http.brReadSome reader 8192
                        pure $
                            Left $
                                if isChallenge Reply {status = code, headers = hdrs, body = start}
                                    then DownloadChallenged rendered
                                    else DownloadStatus rendered code
    -- No Authorization header: a download never carries the token.
    headers :: Option scheme
    headers =
        header "User-Agent" (TE.encodeUtf8 $ renderUserAgent client.settings.userAgent)
            <> header "Accept" "*/*"
    config =
        defaultHttpConfig
            { httpConfigCheckResponse = \_ _ _ -> Nothing
            , httpConfigRedirectCount = 0
            , httpConfigRetryPolicy = client.settings.retryPolicy
            , httpConfigRetryJudge = \_ response ->
                retryReply methodGet (statusCode $ Http.responseStatus response) (Http.responseHeaders response)
            , httpConfigRetryJudgeException = \_ e -> retryException methodGet e
            }
    resolve base location = do
        ref <- either (const $ Left $ "a redirect to something that is not a URL: " <> location) Right $ URI.mkURI location
        absolute <- maybe (Left $ "cannot resolve the redirect " <> location) Right $ URI.relativeTo ref base
        checkDownloadUri absolute


-- | A URL for the log: scheme, host and path, without the query (a
-- storage host's redirect may carry a signature there).
withoutQuery :: URI -> Text
withoutQuery uri = URI.render uri {URI.uriQuery = [], URI.uriFragment = Nothing}


-- | A URL's host, for a message about it.
hostOfUri :: URI -> Text
hostOfUri uri = either (const $ URI.render uri) (URI.unRText . URI.authHost) $ URI.uriAuthority uri
