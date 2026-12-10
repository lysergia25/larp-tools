{- | The one place requests to the forge are made, with req. Every request
here is a GET (or, for a write, a POST) under the API root that carries the configured
User-Agent and, when there is one, the token (redacted from anything
shown); keeps its distance from the previous request; follows no
redirect; and has its reply classified by "LarpTools.Forge.Http.Status"
before anything decodes it. Listings follow @Link: rel="next"@ only
within the API root and check the entries against @x-total-count@.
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
    , timeParam
    , nextStart
    , pageSize
    ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, writeTVar)
import Control.Exception (try)
import Control.Monad (when)
import Control.Retry (RetryPolicyM (..), getRetryPolicyM)
import Data.Aeson (Value (..))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Effectful (Eff, IOE, liftIO, (:>))
import Network.HTTP.Req
    ( GET (..)
    , HttpConfig (..)
    , NoReqBody (..)
    , Option
    , POST (..)
    , ReqBodyJson (..)
    , Url
    , defaultHttpConfig
    , header
    , lbsResponse
    , req
    , responseBody
    , responseStatusCode
    , runReq
    , toVanillaResponse
    , useURI
    )
import Network.HTTP.Types (methodGet, methodPost, statusCode)
import Text.URI (URI)

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE
import Network.HTTP.Client qualified as Http
import Network.HTTP.Req qualified as Req
import Text.URI qualified as URI

import LarpTools.Config.Token (Token, authorization)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http.Paging (Page (..), PageStep (..), decodePage, pageStep)
import LarpTools.Forge.Http.Retry (retryException, retryReply)
import LarpTools.Forge.Http.Status (Reply (..), classify)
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
postOne client path body decode = do
    fetched <- fetch client (Post body) path $ requestUri client path []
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
        -- The request in the exception shows its headers with the token
        -- redacted ('authorization').
        Left (e :: Req.HttpException) -> Left $ Network path $ T.pack $ show e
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
        pure
            Reply
                { status = responseStatusCode response
                , headers = Http.responseHeaders $ toVanillaResponse response
                , body = responseBody response
                }
    method = case outgoing of
        Get -> methodGet
        Post _ -> methodPost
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


-- | The API root, the path's segments, and the query.
requestUri :: Client -> ApiPath -> Query -> URI
requestUri client path query =
    client.apiRoot
        { URI.uriPath =
            Just (False, NE.fromList $ apiPieces <> map piece (apiPathSegments path))
        , URI.uriQuery = [URI.QueryParam (queryKey k) (queryValue v) | (k, v) <- query]
        }
  where
    apiPieces = maybe [] (toList . snd) $ URI.uriPath client.apiRoot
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
