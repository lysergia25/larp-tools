{- | The real client against a local server: paging, statuses, spacing,
retries, the User-Agent on every request, and the token on API requests
only and in no output or log event.
-}
module LarpTools.Forge.HttpTest
    ( tests
    ) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Monad (join)
import Data.Aeson (Value)
import Data.Aeson.Types (Parser, parseJSON)
import Data.ByteString (ByteString)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime (..), addUTCTime, fromGregorian)
import Effectful (Eff, IOE, runEff)
import Hedgehog (evalIO, forAll, property, withTests, (===))
import Network.HTTP.Types (status200, status302, status403, status404, status503)
import Network.Wai (Response, responseLBS)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Network.HTTP.Types.URI qualified as Uri
import Text.URI qualified as URI

import LarpTools.Assert (assertContains, assertLeft, assertNotContains, assertRight)
import LarpTools.Config (defaultUserAgent)
import LarpTools.Fake (runLogCollect)
import LarpTools.Fixture
    ( Recorded (..)
    , fixtureFile
    , jsonReply
    , testClient
    , testClientWith
    , testToken
    , testTokenText
    , withFixture
    )
import LarpTools.Forge.Error (ApiFailure (..), PagingProblem (..), describeApiFailure)
import LarpTools.Forge.Http (Clock (..), getOne, getPages, nextStart)
import LarpTools.Forge.Http.Paging (PageStep (..), pageStep)
import LarpTools.Forge.Types (ApiPath, HostId (..), apiPath, renderUserAgent)
import LarpTools.Log (Log, LogEvent (..), renderLogEvent)


tests :: TestTree
tests =
    testGroup
        "Http"
        [ pageVerdicts
        , paging
        , statuses
        , userAgent
        , token
        , spacing
        , retries
        ]


-- | The paging verdict alone, without a server.
pageVerdicts :: TestTree
pageVerdicts =
    testGroup
        "pageStep"
        [ testCase "no next link: the end, if the count matches the total" $ do
            pageStep root [page 1] 3 3 [("x-total-count", "3")] @?= Right LastPage
            pageStep root [page 1] 3 3 [] @?= Right LastPage
            pageStep root [page 1] 3 3 [("x-total-count", "4")] @?= Left (CountMismatch 4 3)
        , testCase "a next link under the root to a new page is followed" $
            pageStep root [page 1] 50 50 (linkTo $ page 2) @?= Right (NextPage $ page 2)
        , testCase "a next link is refused after an empty page, past the total, off the root, or repeated" $ do
            pageStep root [page 1] 0 0 (linkTo $ page 2) @?= Left EmptyPageWithNext
            pageStep root [page 1] 50 50 (("x-total-count", "40") : linkTo (page 2)) @?= Left (CountMismatch 40 50)
            pageStep root [page 1] 50 50 (linkTo other) @?= Left (ForeignLink $ URI.render other)
            pageStep root [page 1, page 2] 50 100 (linkTo $ page 1) @?= Left (RepeatedLink $ URI.render $ page 1)
        ]
  where
    root = uri "https://forge.test/api/v1"
    page n = uri $ "https://forge.test/api/v1/items?page=" <> T.pack (show (n :: Int))
    other = uri "https://elsewhere.test/api/v1/items?page=2"
    uri = either (error . show) id . URI.mkURI
    linkTo target = [("link", "<" <> TE.encodeUtf8 (URI.render target) <> ">; rel=\"next\"")]


paging :: TestTree
paging =
    testGroup
        "paging"
        [ testCase "follows next links over three pages, with UA, limit and page" $
            withFixture (numbers 107 Nothing) $ \port seen -> do
                client <- testClient port Nothing
                (result, events) <- run $ getPages client items [] int
                assertRight result >>= (@?= [1 .. 107])
                requests <- seen
                map (lookup "page" . queryOf) requests @?= map (Just . Just) ["1", "2", "3"]
                map (lookup "limit" . queryOf) requests @?= replicate 3 (Just (Just "50"))
                [n | PageFetched _ _ n <- events] @?= [50, 50, 7]
        , testCase "a count other than x-total-count is refused" $
            withFixture (numbers 107 (Just 108)) $ \port _ -> do
                client <- testClient port Nothing
                (result, _) <- run $ getPages client items [] int
                assertLeft result >>= (@?= PagingBroken items (CountMismatch 108 107))
        , testCase "null entries are skipped and counted in a log event" $
            withFixture (\_ -> pure $ jsonReply status200 [("x-total-count", "4")] "[1,null,2,null]") $ \port _ -> do
                client <- testClient port Nothing
                (result, events) <- run $ getPages client items [] int
                assertRight result >>= (@?= [1, 2])
                [n | NullsSkipped _ n <- events] @?= [2]
        , testCase "a null page (the timeline's empty answer) is an empty listing" $
            withFixture (\_ -> pure $ jsonReply status200 [("x-total-count", "0")] "null") $ \port _ -> do
                client <- testClient port Nothing
                (result, _) <- run $ getPages client items [] int
                assertRight result >>= (@?= [])
        , testCase "a null page that claims entries is still refused (control)" $
            withFixture (\_ -> pure $ jsonReply status200 [("x-total-count", "2")] "null") $ \port _ -> do
                client <- testClient port Nothing
                (result, _) <- run $ getPages client items [] int
                assertLeft result >>= (@?= PagingBroken items (CountMismatch 2 0))
        , testCase "a next link to another host is refused and not followed" $
            withFixture (\_ -> pure $ jsonReply status200 [] "[]") $ \otherPort otherSeen ->
                withFixture (linkTo $ "http://127.0.0.1:" <> BC.pack (show otherPort) <> "/api/v1/items?page=2") $ \port _ -> do
                    client <- testClient port (Just testToken)
                    (result, _) <- run $ getPages client items [] int
                    assertLeft result >>= \case
                        PagingBroken _ (ForeignLink _) -> pure ()
                        other -> assertFailure $ "expected a foreign link, got " <> show other
                    otherSeen >>= (@?= 0) . length
        , testCase "a next link to a page already fetched is refused" $
            withFixture (\r -> linkTo ("http://127.0.0.1:" <> portOf r <> "/api/v1/items?limit=50&page=1") r) $ \port _ -> do
                client <- testClient port Nothing
                (result, _) <- run $ getPages client items [] int
                assertLeft result >>= \case
                    PagingBroken _ (RepeatedLink _) -> pure ()
                    other -> assertFailure $ "expected a repeated link, got " <> show other
        , testProperty "any number of entries comes back whole and in order" $ withTests 25 $ property $ do
            n <- forAll $ Gen.int $ Range.linear 0 160
            result <- evalIO $ withFixture (numbers n Nothing) $ \port _ -> do
                client <- testClient port Nothing
                fst <$> run (getPages client items [] int)
            result === Right [1 .. n]
        ]
  where
    -- A page of one entry linking to the given URL.
    linkTo url _ = pure $ jsonReply status200 [("link", "<" <> url <> ">; rel=\"next\"")] "[1]"
    portOf r = maybe "0" (BC.takeWhileEnd (/= ':')) $ lookup "host" r.headers


statuses :: TestTree
statuses =
    testGroup
        "statuses"
        [ testCase "a challenge (403, cf-mitigated) is ChallengeBlocked" $ do
            page <- fixtureFile "challenge.html"
            withFixture (\_ -> pure $ responseLBS status403 [("cf-mitigated", "challenge"), ("content-type", "text/html; charset=UTF-8")] page) $ \port _ -> do
                client <- testClient port Nothing
                (result, _) <- run $ getOne client version [] anyValue
                assertLeft result >>= (@?= ChallengeBlocked (HostId "fixture"))
        , testCase "the forge's JSON 403 is Forbidden (positive control)" $
            withFixture (\_ -> pure $ jsonReply status403 [] "{\"message\":\"no\"}") $ \port _ -> do
                client <- testClient port Nothing
                (result, _) <- run $ getOne client version [] anyValue
                assertLeft result >>= (@?= Forbidden version "no")
        , testCase "a 404 is NotFound with the path" $
            withFixture (\_ -> pure $ jsonReply status404 [] "{\"message\":\"x\"}") $ \port _ -> do
                client <- testClient port Nothing
                (result, _) <- run $ getOne client version [] anyValue
                assertLeft result >>= (@?= NotFound version)
        , testCase "a body that does not decode is Undecodable, naming the field" $
            withFixture (\_ -> pure $ jsonReply status200 [] "{\"other\":1}") $ \port _ -> do
                client <- testClient port Nothing
                (result, _) <- run $ getOne client version [] versionField
                assertLeft result >>= \case
                    Undecodable _ why | "version" `T.isInfixOf` T.pack why -> pure ()
                    other -> assertFailure $ "expected Undecodable naming version, got " <> show other
        ]


userAgent :: TestTree
userAgent =
    testCase "every request carries the configured User-Agent" $
        withFixture (numbers 60 Nothing) $ \port seen -> do
            client <- testClient port Nothing
            _ <- run $ getPages client items [] int
            _ <- run $ getOne client version [] anyValue
            requests <- seen
            length requests @?= 3
            map (lookup "user-agent" . (.headers)) requests
                @?= replicate 3 (Just $ TE.encodeUtf8 $ renderUserAgent defaultUserAgent)


token :: TestTree
token =
    testGroup
        "token"
        [ testCase "the token goes to the API host as a token header" $
            withFixture (\_ -> pure $ jsonReply status200 [] "{\"version\":\"1\"}") $ \port seen -> do
                client <- testClient port (Just testToken)
                _ <- run $ getOne client version [] anyValue
                seen >>= (@?= [Just $ "token " <> TE.encodeUtf8 testTokenText]) . map (lookup "authorization" . (.headers))
        , testCase "a redirect is not followed, so the token stays on the API host" $
            withFixture (\_ -> pure $ jsonReply status200 [] "{}") $ \otherPort otherSeen ->
                withFixture (\_ -> pure $ responseLBS status302 [("location", "http://127.0.0.1:" <> BC.pack (show otherPort) <> "/x")] "") $ \port _ -> do
                    client <- testClient port (Just testToken)
                    (result, _) <- run $ getOne client version [] anyValue
                    assertLeft result >>= (@?= UnexpectedStatus version 302)
                    otherSeen >>= (@?= 0) . length
        , testCase "a failed connection's error and the log hold no token" $ do
            -- A port that was just free: nothing listens there now.
            port <- withFixture (\_ -> pure $ jsonReply status200 [] "{}") $ \p _ -> pure p
            client <- testClient port (Just testToken)
            (result, events) <- run $ getOne client version [] anyValue
            failure <- assertLeft result
            case failure of
                Network _ _ -> pure ()
                other -> assertFailure $ "expected a network failure, got " <> show other
            assertNotContains testTokenText $ T.pack $ show failure
            assertNotContains testTokenText $ describeApiFailure failure
            -- What a person or an agent reads: the host, what happened, and
            -- what to do; never the library's dump of the request.
            assertContains ("cannot reach 127.0.0.1:" <> T.pack (show port) <> ": the connection was refused") $ describeApiFailure failure
            assertContains "check the host's url in the config" $ describeApiFailure failure
            mapM_ (\raw -> assertNotContains raw $ describeApiFailure failure) ["HttpException", "Request {", "requestHeaders"]
            mapM_ (assertNotContains testTokenText . renderLogEvent) events
            mapM_ (assertNotContains testTokenText . T.pack . show) events
        ]


spacing :: TestTree
spacing =
    testGroup
        "spacing"
        [ testCase "nextStart: now at first or when the spacing has passed, else the spacing after (pure)" $ do
            let t0 = UTCTime (fromGregorian 2026 1 1) 0
            nextStart 0.3 t0 Nothing @?= t0
            nextStart 0.3 (addUTCTime 1 t0) (Just t0) @?= addUTCTime 1 t0
            nextStart 0.3 (addUTCTime 0.1 t0) (Just t0) @?= addUTCTime 0.3 t0
        , testCase "requests start at least the spacing apart, without real waits" $
            withFixture (\_ -> pure $ jsonReply status200 [] "{}") $ \port _ -> do
                (clock, slept) <- fakeClock
                client <- testClientWith port Nothing 0.3 clock
                (_, events) <- run $ mapM_ (\_ -> getOne client version [] anyValue) [1 .. 3 :: Int]
                slept >>= (@?= [0.3, 0.3])
                [w | Spaced w <- events] @?= [0.3, 0.3]
        , testCase "no spacing, no waits (positive control)" $
            withFixture (\_ -> pure $ jsonReply status200 [] "{}") $ \port _ -> do
                (clock, slept) <- fakeClock
                client <- testClientWith port Nothing 0 clock
                _ <- run $ mapM_ (\_ -> getOne client version [] anyValue) [1 .. 3 :: Int]
                slept >>= (@?= [])
        ]


retries :: TestTree
retries =
    testGroup
        "retries"
        [ testCase "a GET that gets 503 twice is retried and succeeds" $ do
            hits <- newIORef (0 :: Int)
            let handler _ = do
                    n <- atomicModifyIORef' hits $ \h -> (h + 1, h + 1)
                    pure $
                        if n < 3
                            then jsonReply status503 [] "{}"
                            else jsonReply status200 [] "{\"version\":\"1\"}"
            withFixture handler $ \port seen -> do
                client <- testClient port Nothing
                (result, events) <- run $ getOne client version [] anyValue
                _ <- assertRight result
                seen >>= (@?= 3) . length
                [n | Retried _ n <- events] @?= [2]
        , testCase "a challenged 503 is not retried" $
            withFixture (\_ -> pure $ responseLBS status503 [("cf-mitigated", "challenge")] "") $ \port seen -> do
                client <- testClient port Nothing
                (result, _) <- run $ getOne client version [] anyValue
                assertLeft result >>= (@?= ChallengeBlocked (HostId "fixture"))
                seen >>= (@?= 1) . length
        ]


-- | Run client calls with the log collected.
run :: Eff '[Log, IOE] a -> IO (a, [LogEvent])
run = runEff . runLogCollect


-- | A listing of 1 to @n@ at @/api/v1/items@, paged by the request's limit
-- and page, with an @x-total-count@ (the true count unless overridden).
numbers :: Int -> Maybe Int -> Recorded -> IO Response
numbers n claimed request = do
    let query = queryOf request
        param k d = maybe d (read . BC.unpack) $ join (lookup k query)
        limit = param "limit" 30 :: Int
        page = param "page" 1 :: Int
        entries = take limit $ drop ((page - 1) * limit) [1 .. n]
        next = page * limit < n
        self = "http://" <> fromMaybe "" (lookup "host" request.headers)
        link =
            [ ("link", "<" <> self <> "/api/v1/items?limit=" <> BC.pack (show limit) <> "&page=" <> BC.pack (show $ page + 1) <> ">; rel=\"next\"")
            | next
            ]
    pure $ jsonReply status200 (("x-total-count", BC.pack $ show $ fromMaybe n claimed) : link) $ Aeson.encode entries


queryOf :: Recorded -> [(ByteString, Maybe ByteString)]
queryOf request = Uri.parseQuery request.query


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


items, version :: ApiPath
items = apiPath ["items"]
version = apiPath ["version"]


int :: Value -> Parser Int
int = parseJSON


-- | The @version@ field.
versionField :: Value -> Parser Text
versionField = Aeson.withObject "v" (Aeson..: "version")


-- | Accept any JSON: for tests about the reply, not its shape.
anyValue :: Value -> Parser Value
anyValue = pure
