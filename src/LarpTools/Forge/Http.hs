{- | The one place requests to the forge are made, with req. Every request
here is a GET under the API root that carries the configured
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
    , timeParam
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
import Data.List (isPrefixOf)
import Data.Maybe (isJust, mapMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, diffUTCTime, getCurrentTime)
import Effectful (Eff, IOE, liftIO, (:>))
import Network.HTTP.Link (Link, LinkParam (Rel), href, linkParams, parseLinkHeaderBS)
import Network.HTTP.Req
    ( GET (..)
    , HttpConfig (..)
    , NoReqBody (..)
    , Option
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
import Network.HTTP.Types (ResponseHeaders, methodGet, statusCode)
import Text.Read (readMaybe)
import Text.URI (URI)

import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE
import Network.HTTP.Client qualified as Http
import Network.HTTP.Req qualified as Req
import Text.URI qualified as URI

import LarpTools.Config.Token (Token, authorization)
import LarpTools.Forge.Error (ApiFailure (..), PagingProblem (..))
import LarpTools.Forge.Http.Retry (retryException, retryReply)
import LarpTools.Forge.Http.Status (Reply (..), classify)
import LarpTools.Forge.Types
    ( ApiPath
    , BaseUrl
    , HostId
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
    fetched <- fetch client path $ requestUri client path query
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
        <$> fetch client path (requestUri client path [])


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
getPages client path query decode =
    go (1 :: Int) [] firstUri [] 0 0
  where
    firstUri =
        requestUri client path $
            query <> [("limit", T.pack $ show pageSize), ("page", "1")]
    go page visited uri acc received nulls =
        fetch client path uri >>= \case
            Left failure -> pure $ Left failure
            Right reply -> case decodeWith path pageEntries reply.body of
                Left failure -> pure $ Left failure
                Right values -> do
                    logEvent $ PageFetched path page $ length values
                    let entries = mapMaybe nonNull values
                        received' = received + length values
                        nulls' = nulls + length values - length entries
                        total = totalCount reply.headers
                    case traverse (parseEither decode) entries of
                        Left why -> pure $ Left $ Undecodable path why
                        Right decoded -> do
                            let acc' = acc <> decoded
                                broken = pure . Left . PagingBroken path
                            case nextLink reply.headers of
                                Nothing -> do
                                    when (nulls' > 0) $ logEvent $ NullsSkipped path nulls'
                                    pure $ case total of
                                        Just expected
                                            | expected /= received' ->
                                                Left $ PagingBroken path $ CountMismatch expected received'
                                        _ -> Right acc'
                                Just next
                                    | null values -> broken EmptyPageWithNext
                                    | Just expected <- total
                                    , received' > expected ->
                                        broken $ CountMismatch expected received'
                                    | not (withinApi client.apiRoot next) ->
                                        broken $ ForeignLink $ URI.render next
                                    | next `elem` uri : visited -> broken $ RepeatedLink $ URI.render next
                                    | otherwise -> go (page + 1) (uri : visited) next acc' received' nulls'
    nonNull = \case
        Null -> Nothing
        v -> Just v
    -- The forge answers a listing with nothing in it as @null@ (Go's nil
    -- slice), at least for timelines.
    pageEntries = \case
        Null -> pure []
        v -> Aeson.withArray "page" (pure . toList) v


-- | Entries per page: Forgejo's maximum.
pageSize :: Int
pageSize = 50


-- | Wait for the client's turn, send the GET, and classify the reply.
fetch
    :: (IOE :> es, Log :> es)
    => Client
    -> ApiPath
    -> URI
    -> Eff es (Either ApiFailure Reply)
fetch client path uri = do
    waitTurn client
    logEvent $ RequestSent path
    retries <- liftIO $ newIORef (0 :: Int)
    result <- liftIO $ try $ sendGet client (countRetries retries) uri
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
        let start = maybe now (max now . addUTCTime client.settings.spacing) previous
        writeTVar client.nextSlot $ Just start
        pure start
    let wait = diffUTCTime slot now
    when (wait > 0) $ do
        liftIO $ clock.sleep wait
        logEvent $ Spaced wait


-- | One GET, retried by the retry judges, with no redirect followed and
-- every status returned for 'classify' to judge.
sendGet :: Client -> RetryPolicyM IO -> URI -> IO Reply
sendGet client policy uri = case useURI uri of
    Just (Left (url, opts)) -> send url opts
    Just (Right (url, opts)) -> send url opts
    -- Only URIs from 'requestUri' and checked next links reach here.
    Nothing -> ioError $ userError $ "not an http(s) URL: " <> T.unpack (URI.render uri)
  where
    send :: Url scheme -> Option scheme -> IO Reply
    send url opts = do
        response <- runReq config $ req GET url NoReqBody lbsResponse $ opts <> headers
        pure
            Reply
                { status = responseStatusCode response
                , headers = Http.responseHeaders $ toVanillaResponse response
                , body = responseBody response
                }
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
                    methodGet
                    (statusCode $ Http.responseStatus response)
                    (Http.responseHeaders response)
            , httpConfigRetryJudgeException = \_ e -> retryException methodGet e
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


-- | Whether a link stays under the API root: same scheme and authority, and
-- a path that starts with the root's.
withinApi :: URI -> URI -> Bool
withinApi root link =
    URI.uriScheme root == URI.uriScheme link
        && URI.uriAuthority root == URI.uriAuthority link
        && pieces root `isPrefixOf` pieces link
  where
    pieces = maybe [] (toList . snd) . URI.uriPath


-- | The @rel="next"@ target of the @Link@ header, if any.
nextLink :: ResponseHeaders -> Maybe URI
nextLink headers = do
    raw <- lookup "link" headers
    links <- parseLinkHeaderBS raw :: Maybe [Link Text]
    target <- href <$> safeHead (filter isNext links)
    URI.mkURI target
  where
    isNext link = (Rel, "next") `elem` linkParams link
    safeHead = \case
        x : _ -> Just x
        [] -> Nothing


-- | The @x-total-count@ header, if present and a number.
totalCount :: ResponseHeaders -> Maybe Int
totalCount headers = lookup "x-total-count" headers >>= readMaybe . BC.unpack


-- | Decode a body with a parser; the failure names the path and aeson's
-- own path into the JSON.
decodeWith :: ApiPath -> (Value -> Parser a) -> LBS.ByteString -> Either ApiFailure a
decodeWith path decode body =
    first (Undecodable path) $ Aeson.eitherDecode body >>= parseEither decode
