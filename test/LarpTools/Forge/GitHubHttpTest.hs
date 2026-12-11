{- | The client as a GitHub host sees it: its roots, the Bearer token and
headers on every request (Forgejo's as the control), Link-only paging
and search pages, a second before each write, rate limits read from the
reply and retried only for short waits on reads, the raw asset upload,
and GraphQL's errors.
-}
module LarpTools.Forge.GitHubHttpTest
    ( tests
    ) where

import Control.Monad (join)
import Data.Aeson (Value)
import Data.Aeson.Types (Parser, parseJSON)
import Data.ByteString (ByteString)
import Data.IORef (atomicModifyIORef', newIORef)
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Effectful (Eff, IOE, runEff)
import Network.HTTP.Types (status200, status201, status403, status429)
import Network.Wai (Response)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Types.URI qualified as Uri
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Text.URI qualified as URI

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Fake (runLogCollect)
import LarpTools.Fixture (Recorded (..), fakeClock, jsonReply, testClientOf, testToken, testTokenText, withFixture)
import LarpTools.Forge.Error (ApiFailure (..), PagingProblem (..), describeApiFailure)
import LarpTools.Forge.Http
    ( Client
    , Roots (..)
    , getOne
    , getPages
    , getSearchPages
    , getText
    , postGraphQL
    , postOne
    , requestSpacing
    , rootsFor
    , uploadRaw
    )
import LarpTools.Forge.Http.Status (Reply (..), rateLimitOf)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.RateLimit (LimitKind (..), RateLimit (..), rateLimitRetry)
import LarpTools.Forge.Types (ApiPath, HttpMethod (..), apiPath, graphqlPath, mkBaseUrl, uploadsPath)
import LarpTools.Forge.WriteFailure (WriteFailure (..), classifyWrite, writeExitCode)
import LarpTools.Log (Log, LogEvent (..))


tests :: TestTree
tests =
    testGroup
        "GitHub client"
        [ roots
        , requestHeaders
        , paging
        , spacing
        , rateLimits
        , writes
        ]


roots :: TestTree
roots =
    testCase "roots: api.github.com and uploads.github.com for github.com; /api/v3 elsewhere; Forgejo's /api/v1" $ do
        github <- base "https://github.com"
        let gh = rootsFor GitHub github
        URI.render gh.rest @?= "https://api.github.com"
        URI.render gh.uploads @?= "https://uploads.github.com"
        URI.render gh.graphql @?= "https://api.github.com/graphql"
        local <- base "http://127.0.0.1:8080"
        URI.render (rootsFor GitHub local).rest @?= "http://127.0.0.1:8080/api/v3"
        URI.render (rootsFor GitHub local).uploads @?= "http://127.0.0.1:8080/api/uploads"
        forgejo <- base "https://forge.test"
        URI.render (rootsFor Forgejo forgejo).rest @?= "https://forge.test/api/v1"
        URI.render (rootsFor Forgejo forgejo).packages @?= "https://forge.test/api/packages"
  where
    base = either (assertFailure . T.unpack) pure . mkBaseUrl


requestHeaders :: TestTree
requestHeaders =
    testGroup
        "headers"
        [ testCase "GitHub: Bearer, its media type and API version, the user agent, under /api/v3" $
            withFixture (\_ -> pure $ jsonReply status200 [] "{}") $ \port seen -> do
                client <- clientOf GitHub port
                _ <- run $ getOne client user [] anyValue
                [r] <- seen
                r.path @?= ["api", "v3", "user"]
                lookup "authorization" r.headers @?= Just ("Bearer " <> TE.encodeUtf8 testTokenText)
                lookup "accept" r.headers @?= Just "application/vnd.github+json"
                lookup "x-github-api-version" r.headers @?= Just "2022-11-28"
                fmap (BC.isPrefixOf "larp-tools/") (lookup "user-agent" r.headers) @?= Just True
        , testCase "Forgejo (control): token scheme, plain JSON, no version header, under /api/v1" $
            withFixture (\_ -> pure $ jsonReply status200 [] "{}") $ \port seen -> do
                client <- clientOf Forgejo port
                _ <- run $ getOne client user [] anyValue
                [r] <- seen
                r.path @?= ["api", "v1", "user"]
                lookup "authorization" r.headers @?= Just ("token " <> TE.encodeUtf8 testTokenText)
                lookup "accept" r.headers @?= Just "application/json"
                lookup "x-github-api-version" r.headers @?= Nothing
        , testCase "a diff asks for its media type" $
            withFixture (\_ -> pure $ jsonReply status200 [] "diff --git a/x b/x\n") $ \port seen -> do
                client <- clientOf GitHub port
                (result, _) <- run $ getText client (apiPath ["repos", "o", "r", "pulls", "1"]) (Just "application/vnd.github.diff")
                assertRight result >>= (@?= "diff --git a/x b/x\n")
                seen >>= (@?= [Just "application/vnd.github.diff"]) . map (lookup "accept" . (.headers))
        ]


paging :: TestTree
paging =
    testGroup
        "paging"
        [ testCase "per_page=100, Link only (no x-total-count), next links under /repositories/ followed" $
            withFixture (linkPages 250) $ \port seen -> do
                client <- clientOf GitHub port
                (result, _) <- run $ getPages client items [] int
                assertRight result >>= (@?= [1 .. 250])
                requests <- seen
                map (lookup "per_page" . queryOf) requests @?= replicate 3 (Just (Just "100"))
                map (.path) requests @?= [["api", "v3", "items"], ["api", "v3", "repositories", "1", "items"], ["api", "v3", "repositories", "1", "items"]]
        , testCase "search pages: items checked against total_count; a short count and a timeout refused" $ do
            withFixture (\_ -> pure $ jsonReply status200 [] "{\"total_count\":2,\"incomplete_results\":false,\"items\":[1,2]}") $ \port _ -> do
                client <- clientOf GitHub port
                (result, _) <- run $ getSearchPages client search [] int
                assertRight result >>= (@?= [1, 2])
            withFixture (\_ -> pure $ jsonReply status200 [] "{\"total_count\":3,\"incomplete_results\":false,\"items\":[1,2]}") $ \port _ -> do
                client <- clientOf GitHub port
                (result, _) <- run $ getSearchPages client search [] int
                assertLeft result >>= (@?= PagingBroken search (CountMismatch 3 2))
            withFixture (\_ -> pure $ jsonReply status200 [] "{\"total_count\":2,\"incomplete_results\":true,\"items\":[1,2]}") $ \port _ -> do
                client <- clientOf GitHub port
                (result, _) <- run $ getSearchPages client search [] int
                assertLeft result >>= (@?= PagingBroken search SearchIncomplete)
        ]
  where
    search = apiPath ["search", "issues"]


spacing :: TestTree
spacing =
    testGroup
        "spacing"
        [ testCase "requestSpacing: a GitHub write waits at least a second; its reads and Forgejo keep the spacing (pure)" $ do
            [requestSpacing GitHub m 0.3 | m <- [HttpPost, HttpPatch, HttpPut, HttpDelete]] @?= replicate 4 1
            requestSpacing GitHub HttpGet 0.3 @?= 0.3
            requestSpacing GitHub HttpPost 2 @?= 2
            requestSpacing Forgejo HttpPost 0.3 @?= 0.3
        , testCase "a write after a read waits a second on GitHub" $
            withFixture (\_ -> pure $ jsonReply status200 [] "{}") $ \port _ -> do
                (clock, slept) <- fakeClock
                client <- testClientOf GitHub port (Just testToken) 0.3 clock
                _ <- run $ getOne client user [] anyValue
                _ <- run $ postOne client user (Aeson.object []) anyValue
                slept >>= (@?= [1])
        ]


rateLimits :: TestTree
rateLimits =
    testGroup
        "rate limits"
        [ testCase "rateLimitOf: retry-after, the reset of a spent limit, a bare 429, a secondary message; a plain 403 is none" $ do
            rateLimitOf t0 (Reply 403 [("retry-after", "30")] "{}") @?= Just (RateLimit SecondaryLimit (addUTCTime 30 t0))
            rateLimitOf t0 (Reply 403 [("x-ratelimit-remaining", "0"), ("x-ratelimit-reset", "1796972496")] "{}")
                @?= Just (RateLimit PrimaryLimit (posix 1796972496))
            rateLimitOf t0 (Reply 429 [] "{}") @?= Just (RateLimit SecondaryLimit (addUTCTime 60 t0))
            rateLimitOf t0 (Reply 403 [] "{\"message\":\"You have exceeded a secondary rate limit.\"}") @?= Just (RateLimit SecondaryLimit (addUTCTime 60 t0))
            rateLimitOf t0 (Reply 403 [("x-ratelimit-remaining", "12")] "{\"message\":\"Must have admin rights\"}") @?= Nothing
            rateLimitOf t0 (Reply 404 [("retry-after", "30")] "{}") @?= Nothing
        , testCase "rateLimitRetry: reads only, short waits, doubling, twice at most (pure)" $ do
            let limit s = RateLimit SecondaryLimit (addUTCTime s t0)
            rateLimitRetry HttpGet t0 0 (limit 30) @?= Just 30
            rateLimitRetry HttpGet t0 1 (limit 30) @?= Just 60
            rateLimitRetry HttpGet t0 2 (limit 30) @?= Nothing
            rateLimitRetry HttpGet t0 0 (limit 121) @?= Nothing
            rateLimitRetry HttpGet t0 1 (limit 61) @?= Nothing
            rateLimitRetry HttpPost t0 0 (limit 1) @?= Nothing
            rateLimitRetry HttpGet t0 0 (limit (-5)) @?= Just 1
        , testCase "a read that hits a secondary limit waits retry-after and is sent again" $ do
            hits <- newIORef (0 :: Int)
            let handler _ = do
                    n <- atomicModifyIORef' hits $ \h -> (h + 1, h + 1)
                    pure $ if n == 1 then jsonReply status403 [("retry-after", "7")] "{}" else jsonReply status200 [] "{}"
            withFixture handler $ \port seen -> do
                (clock, slept) <- fakeClock
                client <- testClientOf GitHub port (Just testToken) 0 clock
                (result, events) <- run $ getOne client user [] anyValue
                _ <- assertRight result
                slept >>= (@?= [7])
                seen >>= (@?= 2) . length
                [w | RateLimitWait _ w <- events] @?= [7]
        , testCase "a write that hits a limit is not sent again, and nothing was written" $
            withFixture (\_ -> pure $ jsonReply status429 [("retry-after", "1")] "{}") $ \port seen -> do
                (clock, _) <- fakeClock
                client <- testClientOf GitHub port (Just testToken) 0 clock
                (result, _) <- run $ postOne client user (Aeson.object []) anyValue
                assertLeft result >>= \case
                    RateLimited _ limit -> limit.kind @?= SecondaryLimit
                    other -> assertFailure $ "expected RateLimited, got " <> show other
                seen >>= (@?= 1) . length
        , testCase "a rate-limited write was not written: exit 3, not the maybe-written 5" $ do
            let limited = classifyWrite $ RateLimited user (RateLimit SecondaryLimit t0)
            limited @?= NotWritten (RateLimited user (RateLimit SecondaryLimit t0))
            writeExitCode limited @?= 3
        , testCase "a spent hourly limit fails at once, naming when to try again" $
            withFixture (\_ -> pure $ jsonReply status403 [("x-ratelimit-remaining", "0"), ("x-ratelimit-reset", "1767229200")] "{}") $ \port seen -> do
                (clock, slept) <- fakeClock
                client <- testClientOf GitHub port (Just testToken) 0 clock
                (result, _) <- run $ getOne client user [] anyValue
                failure <- assertLeft result
                assertContains "hourly rate limit is spent; try again after 2026-01-01T01:00:00Z" $ describeApiFailure failure
                slept >>= (@?= [])
                seen >>= (@?= 1) . length
        ]
  where
    t0 = UTCTime (fromGregorian 2026 12 11) 0
    posix n = addUTCTime (fromInteger n) (UTCTime (fromGregorian 1970 1 1) 0)


writes :: TestTree
writes =
    testGroup
        "writes"
        [ testCase "an asset upload: the file's bytes as octet-stream on the upload root, named in the query" $
            withSystemTempDirectory "upload" $ \dir -> do
                let file = dir </> "a.zip"
                LBS.writeFile file "zip-bytes"
                withFixture (\_ -> pure $ jsonReply status201 [] "{\"id\":5}") $ \port seen -> do
                    client <- clientOf GitHub port
                    (result, _) <- run $ uploadRaw client (uploadsPath ["repos", "o", "r", "releases", "1", "assets"]) [("name", "a.zip")] file anyValue
                    _ <- assertRight result
                    [r] <- seen
                    r.path @?= ["api", "uploads", "repos", "o", "r", "releases", "1", "assets"]
                    r.query @?= "?name=a.zip"
                    r.body @?= "zip-bytes"
                    lookup "content-type" r.headers @?= Just "application/octet-stream"
        , testCase "GraphQL: data decoded; errors with HTTP 200 are GraphQLErrors" $ do
            withFixture (\_ -> pure $ jsonReply status200 [] "{\"data\":{\"x\":1}}") $ \port seen -> do
                client <- clientOf GitHub port
                (result, _) <- run $ postGraphQL client "mutation { x }" (Aeson.object []) (Aeson.withObject "d" (Aeson..: "x"))
                assertRight result >>= (@?= (1 :: Int))
                seen >>= (@?= [["api", "graphql"]]) . map (.path)
            withFixture (\_ -> pure $ jsonReply status200 [] "{\"data\":null,\"errors\":[{\"message\":\"Could not resolve to a node\"}]}") $ \port _ -> do
                client <- clientOf GitHub port
                (result, _) <- run $ postGraphQL client "mutation { x }" (Aeson.object []) anyValue
                assertLeft result >>= (@?= GraphQLErrors graphqlPath ["Could not resolve to a node"])
        ]


-- | A token-bearing client of the forge, no spacing, a clock that never
-- waits.
clientOf :: ForgeKind -> Int -> IO Client
clientOf kind port = fakeClock >>= \(clock, _) -> testClientOf kind port (Just testToken) 0 clock


-- | 1 to @n@ in pages of @per_page@, the next link under
-- @/api/v3/repositories/1/items@ as GitHub writes them, no total.
linkPages :: Int -> Recorded -> IO Response
linkPages n request = do
    let query = queryOf request
        param k d = maybe d (read . BC.unpack) $ join (lookup k query)
        size = param "per_page" 30 :: Int
        page = param "page" 1 :: Int
        entries = take size $ drop ((page - 1) * size) [1 .. n]
        self = "http://" <> fromMaybe "" (lookup "host" request.headers)
        link =
            [ ("link", "<" <> self <> "/api/v3/repositories/1/items?per_page=" <> BC.pack (show size) <> "&page=" <> BC.pack (show $ page + 1) <> ">; rel=\"next\"")
            | page * size < n
            ]
    pure $ jsonReply status200 link $ Aeson.encode entries


queryOf :: Recorded -> [(ByteString, Maybe ByteString)]
queryOf request = Uri.parseQuery request.query


run :: Eff '[Log, IOE] a -> IO (a, [LogEvent])
run = runEff . runLogCollect


items, user :: ApiPath
items = apiPath ["items"]
user = apiPath ["user"]


int :: Value -> Parser Int
int = parseJSON


anyValue :: Value -> Parser Value
anyValue = pure
