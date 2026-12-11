{- | The one place requests to the forge are made, with req. Every API
request (a GET, or for a write a POST, PATCH, PUT, DELETE or file upload)
goes under one of the forge's API roots ('rootsFor': Forgejo's
@/api/v1@, GitHub's @api.github.com@ and its upload host), carries the
configured User-Agent and, when there is one, the token (redacted from
anything shown) in the forge's scheme; keeps its distance from the
previous request (on GitHub at least a second before a write, as its
best practices ask); follows no redirect; and has its reply classified
by "LarpTools.Forge.Http.Status" before anything decodes it. Listings
follow @Link: rel="next"@ only within the API root and check the entries
against the total the forge states (@x-total-count@ on Forgejo, a
search's @total_count@ on GitHub). Only reads are retried: after a
gateway error, a broken connection, or a short rate limit.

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
    , clientForge
    , Roots (..)
    , rootsFor
    , requestSpacing

      -- * Requests
    , Query
    , getOne
    , getPages
    , getText
    , getSearchPages
    , postOne
    , patchOne
    , putOne
    , deleteOne
    , uploadOne
    , uploadRaw
    , putFile
    , postGraphQL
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
import Control.Monad (void, when, (>=>))
import Control.Retry (RetryPolicyM (..), getRetryPolicyM)
import Data.Aeson (Value (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Either (fromRight)
import Data.Foldable (toList)
import Data.Functor ((<&>))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe, isJust)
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
import LarpTools.Forge.Http.Paging (Page (..), PageStep (..), decodePage, decodeSearchPage, pageStep)
import LarpTools.Forge.Http.Retry (retryException, retryReply)
import LarpTools.Forge.Http.Status (Reply (..), classify, isChallenge)
import LarpTools.Forge.Http.Transport (transportOf, transportOfHttp)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.RateLimit (rateLimitRetry)
import LarpTools.Forge.Transport (Transport, describeTransport)
import LarpTools.Forge.Types
    ( ApiPath
    , ApiRoot (..)
    , BaseUrl
    , HostId
    , HttpMethod (..)
    , UserAgent
    , apiPathPieces
    , apiPathRoot
    , baseHost
    , baseUri
    , graphqlPath
    , renderTimestamp
    , renderUserAgent
    )
import LarpTools.IOProblem (describeIOProblem, ioProblem)
import LarpTools.Log (Log, LogEvent (..), logEvent)


-- | What a client needs; build one with 'newClient'.
data ClientSettings = ClientSettings
    { hostId :: HostId
    , forge :: ForgeKind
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
    , roots :: Roots
    , nextSlot :: TVar (Maybe UTCTime)
    }


-- | A client with no request made yet.
newClient :: ClientSettings -> IO Client
newClient settings = do
    nextSlot <- newTVarIO Nothing
    pure Client {settings, roots = rootsFor settings.forge settings.baseUrl, nextSlot}


-- | The host the client talks to, for error messages.
clientHostId :: Client -> HostId
clientHostId client = client.settings.hostId


-- | The forge the client talks to; each effect's interpreter picks its
-- requests by it.
clientForge :: Client -> ForgeKind
clientForge client = client.settings.forge


-- | Where each 'ApiRoot' is on a host.
data Roots = Roots
    { rest :: URI
    , packages :: URI
    , uploads :: URI
    , graphql :: URI
    }
    deriving stock (Eq, Show)


-- | A host's API roots. Forgejo: @<url>/api/v1@ and @<url>/api/packages@
-- (uploads go to the REST root; there is no GraphQL). GitHub:
-- @https://api.github.com@, @https://uploads.github.com@ and
-- @https://api.github.com/graphql@ for @github.com@; any other host is
-- laid out as GitHub Enterprise Server is (@<url>/api/v3@,
-- @<url>/api/uploads@, @<url>/api/graphql@), which the tests' local
-- server uses.
rootsFor :: ForgeKind -> BaseUrl -> Roots
rootsFor kind base = case kind of
    Forgejo ->
        let rest = under base ["api", "v1"]
         in Roots {rest, packages = under base ["api", "packages"], uploads = rest, graphql = rest}
    GitHub
        | baseHost base == "github.com" ->
            Roots
                { rest = onHost "api.github.com" []
                , packages = onHost "api.github.com" []
                , uploads = onHost "uploads.github.com" []
                , graphql = onHost "api.github.com" ["graphql"]
                }
        | otherwise ->
            let rest = under base ["api", "v3"]
             in Roots {rest, packages = rest, uploads = under base ["api", "uploads"], graphql = under base ["api", "graphql"]}
  where
    under b segments = (baseUri b) {URI.uriPath = path segments}
    onHost host segments =
        (baseUri base)
            { URI.uriAuthority = Right $ URI.Authority {URI.authUserInfo = Nothing, URI.authHost = either (error . show) id (URI.mkHost host), URI.authPort = Nothing}
            , URI.uriPath = path segments
            }
    path segments = (False,) <$> NE.nonEmpty (map piece segments)


-- | The least time between the start of the previous request and this
-- one: the configured spacing, and on GitHub at least a second before a
-- write ("Best practices for using the REST API": wait at least a second
-- between mutative requests).
requestSpacing :: ForgeKind -> HttpMethod -> NominalDiffTime -> NominalDiffTime
requestSpacing kind method spacing = case (kind, method) of
    (GitHub, m) | m /= HttpGet -> max 1 spacing
    _ -> spacing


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


-- | A plain-text reply, such as a pull request's diff, asked for with the
-- media type given (GitHub's @application/vnd.github.diff@), else the
-- usual one; bytes that are not UTF-8 become U+FFFD.
getText
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Maybe BS.ByteString
    -> Eff es (Either ApiFailure Text)
getText client path accept =
    fmap (TE.decodeUtf8With TE.lenientDecode . LBS.toStrict . (.body))
        <$> fetch client (GetAs accept) path (requestUri client path [])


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


-- | PUT a JSON body and decode the reply. Never retried.
putOne
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Value
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure a)
putOne client path body = writeOne client (PutJson body) path []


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


-- | POST a file's bytes as the request body, as
-- @application/octet-stream@ (GitHub's release-asset upload, on its
-- upload host), and decode the reply. The file streams from disk. Never
-- retried.
uploadRaw
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Query
    -> FilePath
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure a)
uploadRaw client path query file = writeOne client (UploadBytes file) path query


-- | POST a GraphQL query with its variables (GitHub's GraphQL endpoint)
-- and decode the answer's @data@. Answers that hold @errors@ come with
-- HTTP 200; they are 'GraphQLErrors'. Never retried.
postGraphQL
    :: (IOE :> es, Log :> es)
    => Client
    -> Text
    -> Value
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure a)
postGraphQL client query variables decode =
    writeOne client (Post $ object ["query" .= query, "variables" .= variables]) graphqlPath [] pure
        <&> (>>= graphQLData >=> first (Undecodable graphqlPath) . parseEither decode)
  where
    graphQLData answer =
        case parseEither (withObject "GraphQL" $ \o -> (,) <$> o .:? "data" <*> o .:? "errors") answer of
            Left why -> Left $ Undecodable graphqlPath why
            Right (_, Just (errors :: [Value])) | not (null errors) -> Left $ GraphQLErrors graphqlPath $ map message errors
            Right (Just d, _) -> Right d
            Right (Nothing, _) -> Left $ Undecodable graphqlPath "no data and no errors"
    message = fromRight "an error with no message" . parseEither (withObject "error" (.: "message"))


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
getPages client = pagesOf client decodePage


-- | Every match of a GitHub search (@/search/issues@ and the like): the
-- pages' @items@, in order, checked against @total_count@. A search that
-- timed out fails.
getSearchPages
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> Query
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure [a])
getSearchPages client = pagesOf client decodeSearchPage


-- | A paged listing whose pages the decoder reads.
pagesOf
    :: (IOE :> es, Log :> es)
    => Client
    -> (ApiPath -> (Value -> Parser a) -> LBS.ByteString -> Either ApiFailure (Page a))
    -> ApiPath
    -> Query
    -> (Value -> Parser a)
    -> Eff es (Either ApiFailure [a])
pagesOf client decodeAPage path query decode = go (1 :: Int) [] firstUri [] 0 0
  where
    firstUri = requestUri client path $ query <> pageQuery client.settings.forge
    go page fetched uri acc received nulls =
        fetch client Get path uri >>= \case
            Left failure -> pure $ Left failure
            Right reply -> case decodeAPage path decode reply.body of
                Left failure -> pure $ Left failure
                Right p -> do
                    logEvent $ PageFetched path page p.slots
                    let received' = received + p.slots
                        nulls' = nulls + p.nulls
                    case pageStep client.roots.rest (uri : fetched) p.slots received' p.total reply.headers of
                        Left problem -> pure $ Left $ PagingBroken path problem
                        Right (NextPage next) -> go (page + 1) (uri : fetched) next (acc <> p.entries) received' nulls'
                        Right LastPage -> do
                            when (nulls' > 0) $ logEvent $ NullsSkipped path nulls'
                            pure $ Right $ acc <> p.entries


-- | Entries per page: Forgejo's maximum. GitHub's is 100
-- ("Using pagination in the REST API").
pageSize :: ForgeKind -> Int
pageSize = \case
    Forgejo -> 50
    GitHub -> 100


-- | The first page's query: Forgejo's @limit@ and @page@, GitHub's
-- @per_page@ (its next links carry the page).
pageQuery :: ForgeKind -> Query
pageQuery kind = case kind of
    Forgejo -> [("limit", size), ("page", "1")]
    GitHub -> [("per_page", size)]
  where
    size = T.pack $ show $ pageSize kind


-- | A request's method, with the body a write sends.
data Outgoing
    = Get
    | -- | A GET asking for a media type other than the usual one.
      GetAs (Maybe BS.ByteString)
    | Post Value
    | Patch Value
    | PutJson Value
    | Delete
    | -- | A file as the multipart field @attachment@, with the name the
      -- forge records.
      Upload Text FilePath
    | -- | A file's bytes as a POST's body (GitHub's asset upload).
      UploadBytes FilePath
    | -- | A file's bytes as a PUT's body.
      Put FilePath


-- | Wait for the client's turn, send the request, and classify the reply.
fetch
    :: (IOE :> es, Log :> es)
    => Client
    -> Outgoing
    -> ApiPath
    -> URI
    -> Eff es (Either ApiFailure Reply)
fetch client outgoing path uri = attempt 0
  where
    attempt limited = do
        waitTurn client $ methodOf outgoing
        logEvent $ RequestSent (methodOf outgoing) path
        retries <- liftIO $ newIORef (0 :: Int)
        result <- liftIO $ try $ send client (countRetries retries) outgoing uri
        retried <- liftIO $ readIORef retries
        when (retried > 0) $ logEvent $ Retried path retried
        now <- liftIO client.settings.clock.now
        case result of
            Left (e :: Req.HttpException) -> pure $ Left $ Network path $ transportOf (hostOfUri uri) e
            Right reply -> case classify now client.settings.hostId path reply of
                Nothing -> pure $ Right reply
                Just (RateLimited _ limit)
                    | Just wait <- rateLimitRetry (methodOf outgoing) now limited limit -> do
                        logEvent $ RateLimitWait path wait
                        liftIO $ client.settings.clock.sleep wait
                        attempt (limited + 1)
                Just failure -> pure $ Left failure
    countRetries ref =
        RetryPolicyM $ \status -> do
            delay <- getRetryPolicyM client.settings.retryPolicy status
            when (isJust delay) $ modifyIORef' ref (+ 1)
            pure delay


-- | Reserve the next start time for a request of the method, at least
-- its 'requestSpacing' after the previous one, and sleep until it.
waitTurn :: (IOE :> es, Log :> es) => Client -> HttpMethod -> Eff es ()
waitTurn client method = do
    let clock = client.settings.clock
        spacing = requestSpacing client.settings.forge method client.settings.spacing
    now <- liftIO clock.now
    slot <- liftIO $ atomically $ do
        previous <- readTVar client.nextSlot
        let start = nextStart spacing now previous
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
    GetAs _ -> HttpGet
    Post _ -> HttpPost
    Patch _ -> HttpPatch
    PutJson _ -> HttpPut
    Delete -> HttpDelete
    Upload _ _ -> HttpPost
    UploadBytes _ -> HttpPost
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
            Get -> req GET url NoReqBody lbsResponse $ opts <> headers Nothing
            GetAs accept -> req GET url NoReqBody lbsResponse $ opts <> headers accept
            Post body -> req POST url (ReqBodyJson body) lbsResponse $ opts <> headers Nothing
            Patch body -> req PATCH url (ReqBodyJson body) lbsResponse $ opts <> headers Nothing
            PutJson body -> req PUT url (ReqBodyJson body) lbsResponse $ opts <> headers Nothing
            Delete -> req DELETE url NoReqBody lbsResponse $ opts <> headers Nothing
            Upload name file -> do
                multipart <- reqBodyMultipart [(Multipart.partFileSource "attachment" file) {Multipart.partFilename = Just $ T.unpack name}]
                req POST url multipart lbsResponse $ opts <> headers Nothing
            UploadBytes file ->
                req POST url (ReqBodyFile file) lbsResponse $
                    opts <> headers Nothing <> header "Content-Type" "application/octet-stream"
            Put file -> req PUT url (ReqBodyFile file) lbsResponse $ opts <> headers Nothing
        pure
            Reply
                { status = responseStatusCode response
                , headers = Http.responseHeaders $ toVanillaResponse response
                , body = responseBody response
                }
    method = case methodOf outgoing of
        HttpGet -> methodGet
        HttpPost -> methodPost
        HttpPatch -> methodPatch
        HttpDelete -> methodDelete
        HttpPut -> methodPut
    forge = client.settings.forge
    headers :: Maybe BS.ByteString -> Option scheme
    headers accept =
        header "User-Agent" (TE.encodeUtf8 $ renderUserAgent client.settings.userAgent)
            <> header "Accept" (fromMaybe (defaultAccept forge) accept)
            <> versionHeader forge
            <> maybe mempty (authorization forge) client.settings.token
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


-- | The media type a forge's API answers in: JSON, and on GitHub its
-- own (@application/vnd.github+json@, "Getting started with the REST
-- API").
defaultAccept :: ForgeKind -> BS.ByteString
defaultAccept = \case
    Forgejo -> "application/json"
    GitHub -> "application/vnd.github+json"


-- | GitHub's REST API version the tool is written against
-- (@X-GitHub-Api-Version@); Forgejo has none.
versionHeader :: ForgeKind -> Option scheme
versionHeader = \case
    Forgejo -> mempty
    GitHub -> header "X-GitHub-Api-Version" "2022-11-28"


-- | The path's root on the host, the path's segments under it, and the
-- query.
requestUri :: Client -> ApiPath -> Query -> URI
requestUri client path query =
    root
        { URI.uriPath = (False,) <$> NE.nonEmpty (map piece $ rootPieces <> apiPathPieces path)
        , URI.uriQuery = [URI.QueryParam (queryKey k) (queryValue v) | (k, v) <- query]
        }
  where
    root = case apiPathRoot path of
        RestRoot -> client.roots.rest
        PackagesRoot -> client.roots.packages
        UploadsRoot -> client.roots.uploads
        GraphQLRoot -> client.roots.graphql
    rootPieces = maybe [] (map URI.unRText . toList . snd) $ URI.uriPath root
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
        waitTurn client HttpGet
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
