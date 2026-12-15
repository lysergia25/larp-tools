{- | A local HTTP server for the real client to talk to: each test gives a
handler, and the server records every request it receives (with its
body), so a test can check headers, payloads and count calls without
timing or shared state.
-}
module LarpTools.Fixture
    ( Recorded (..)
    , Handler
    , withFixture
    , withFixtureOwnPort
    , withRefusedPort
    , testClient
    , testClientWith
    , testClientOf
    , fakeClock
    , newCounter
    , testToken
    , testTokenText
    , jsonReply
    , fixtureFile
    ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO, stateTVar, writeTVar)
import Control.Exception (bracket)
import Control.Monad ((>=>))
import Control.Retry (constantDelay, limitRetries)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian)
import Network.HTTP.Types (Header, Method, ResponseHeaders, Status, hContentType)
import Network.Wai (Application, Response, pathInfo, rawQueryString, requestHeaders, requestMethod, responseLBS, strictRequestBody)
import Network.Wai.Handler.Warp (testWithApplication)

import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.Socket qualified as Socket

import LarpTools.Config (defaultUserAgent)
import LarpTools.Config.Token (Token, tokenFromBytes)
import LarpTools.Forge.Http (Client, ClientSettings (..), Clock (..), newClient, systemClock)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Types (HostId (..), mkBaseUrl)


-- | One request as the server saw it.
data Recorded = Recorded
    { method :: Method
    , path :: [Text]
    , query :: ByteString
    , headers :: [Header]
    , body :: LBS.ByteString
    }
    deriving stock (Show)


-- | Answer a request; the server records it first.
type Handler = Recorded -> IO Response


-- | Run a server with the handler; the action gets its port and a reader
-- for the requests so far, oldest first.
withFixture :: Handler -> (Int -> IO [Recorded] -> IO a) -> IO a
withFixture handler action = do
    seen <- newTVarIO []
    testWithApplication (pure $ app seen) $ \port ->
        action port (reverse <$> readTVarIO seen)
  where
    app :: TVar [Recorded] -> Application
    app seen request respond = do
        body <- strictRequestBody request
        let recorded =
                Recorded
                    { method = requestMethod request
                    , path = pathInfo request
                    , query = rawQueryString request
                    , headers = requestHeaders request
                    , body
                    }
        atomically $ modifyTVar' seen (recorded :)
        handler recorded >>= respond


-- | 'withFixture' for a handler that needs the server's own port (to
-- write URLs back to itself).
withFixtureOwnPort :: (Int -> Handler) -> (Int -> IO [Recorded] -> IO a) -> IO a
withFixtureOwnPort handler action = do
    portRef <- newTVarIO 0
    withFixture (\r -> readTVarIO portRef >>= \port -> handler port r) $ \port seen -> do
        atomically $ writeTVar portRef port
        action port seen


-- | A counter for a handler: 1 on the first call, then 2, and so on.
newCounter :: IO (IO Int)
newCounter = do
    count <- newTVarIO (0 :: Int)
    pure $ atomically $ stateTVar count $ \k -> (k + 1, k + 1)


-- | The token the suite uses: distinct enough to find anywhere it leaks.
testTokenText :: Text
testTokenText = "s3cr3t-test-token-4f9a"


-- | 'testTokenText' as a token.
testToken :: Token
testToken = tokenFromBytes $ TE.encodeUtf8 testTokenText


-- | A client for a fixture's port: no spacing, instant retries, the real
-- clock, the default user agent.
testClient :: Int -> Maybe Token -> IO Client
testClient port token = testClientWith port token 0 systemClock


-- | 'testClient' with a spacing and a clock.
testClientWith :: Int -> Maybe Token -> NominalDiffTime -> Clock -> IO Client
testClientWith = testClientOf Forgejo


-- | A client of a forge for a fixture's port. A GitHub client's roots on
-- the loopback host are GitHub Enterprise's (@/api/v3@, @/api/uploads@,
-- @/api/graphql@).
testClientOf :: ForgeKind -> Int -> Maybe Token -> NominalDiffTime -> Clock -> IO Client
testClientOf forge port token spacing clock = do
    baseUrl <-
        either (fail . T.unpack) pure $
            mkBaseUrl $
                "http://127.0.0.1:" <> T.pack (show port)
    newClient
        ClientSettings
            { hostId = HostId "fixture"
            , forge
            , baseUrl
            , userAgent = defaultUserAgent
            , token
            , spacing
            , clock
            , retryPolicy = constantDelay 0 <> limitRetries 2
            }


-- | A clock that never waits: 'sleep' moves its time on and records how
-- long it was asked to wait.
fakeClock :: IO (Clock, IO [NominalDiffTime])
fakeClock = do
    time <- newTVarIO $ UTCTime (fromGregorian 2026 1 1) 0
    sleeps <- newTVarIO []
    let clock =
            Clock
                { now = readTVarIO time
                , sleep = \d -> atomically $ do
                    modifyTVar' time (addUTCTime d)
                    modifyTVar' sleeps (d :)
                }
    pure (clock, reverse <$> readTVarIO sleeps)


-- | A reply with a JSON content type.
jsonReply :: Status -> ResponseHeaders -> LBS.ByteString -> Response
jsonReply status headers =
    responseLBS status ((hContentType, "application/json;charset=utf-8") : headers)


-- | A file under @test/fixtures/@.
fixtureFile :: FilePath -> IO LBS.ByteString
fixtureFile name = LBS.readFile $ "test/fixtures/" <> name


-- | Run with a local TCP port that refuses every connection: a socket bound
-- to it that never listens holds it for the whole run, so no other test's
-- server can take the port meanwhile and accept the connection instead.
withRefusedPort :: (Int -> IO a) -> IO a
withRefusedPort act = bracket open Socket.close (Socket.socketPort >=> act . fromIntegral)
  where
    open = do
        sock <- Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol
        Socket.bind sock $ Socket.SockAddrInet 0 $ Socket.tupleToHostAddress (127, 0, 0, 1)
        pure sock
