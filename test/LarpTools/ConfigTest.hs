{- | The config file: the example parses, and each validation refuses what
it should with the same file otherwise valid (the positive control).
-}
module LarpTools.ConfigTest
    ( tests
    ) where

import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Config
    ( Config (..)
    , HostConfig (..)
    , Repos (..)
    , defaultUserAgent
    , minimumSpacing
    , parseConfig
    , spacingSeconds
    )
import LarpTools.Config.Token (EnvVar (..), TokenOrigin (..))
import LarpTools.Forge.Types
    ( HostId (..)
    , RepoRef
    , parseRepoRef
    , renderBaseUrl
    , renderUserAgent
    )


tests :: TestTree
tests =
    testGroup
        "Config"
        [ testCase "the example config parses to its values" $ do
            text <- T.readFile "config.example.toml"
            config <- assertRight $ parseConfig text
            config.host.hostId @?= HostId "exzotik"
            renderBaseUrl config.host.baseUrl @?= "https://larp.exzotikfruit.com"
            config.host.tokenEnv @?= EnvVar "LARP_TOKEN"
            config.host.tokenFrom @?= FromEnv :| [FromZshrcLocal]
            config.host.userAgent @?= defaultUserAgent
            config.host.spacing @?= minimumSpacing
            config.repos.upstream @?= repo "larpcity/larp"
            config.repos.fork @?= repo "user01/larp"
        , testCase "the minimal config parses (positive control for the refusals)" $
            void (assertRight (parseConfig minimal))
        , testCase "an unknown key is refused, naming it" $ do
            errs <- assertLeft $ parseConfig $ withHost "typo = 1"
            assertContains "typo" $ T.unlines errs
        , testCase "a user agent that is not larp-tools/<version> is refused" $ do
            mapM_
                (\ua -> assertLeft $ parseConfig $ withHost $ "user-agent = \"" <> ua <> "\"")
                ["Mozilla/5.0", "curl/8.0", "larp-tools/", "larp-tools/1 (Mozilla compatible)", "larp-tools/1 curl"]
            config <- assertRight $ parseConfig $ withHost "user-agent = \"larp-tools/0.2\""
            renderUserAgent config.host.userAgent @?= "larp-tools/0.2"
        , testCase "the default user agent is larp-tools/<version>" $
            assertContains "larp-tools/0." $
                renderUserAgent defaultUserAgent
        , testCase "spacing below 300 ms is refused; 300 ms is accepted" $ do
            errs <- assertLeft $ parseConfig $ withHost "spacing-ms = 299"
            assertContains "spacing-ms" $ T.unlines errs
            config <- assertRight $ parseConfig $ withHost "spacing-ms = 300"
            spacingSeconds config.host.spacing @?= 0.3
        , testCase "plain http is refused except on a loopback host" $ do
            _ <- assertLeft $ parseConfig $ withUrl "http://forge.test"
            _ <- assertLeft $ parseConfig $ withUrl "https://forge.test/sub"
            _ <- assertRight $ parseConfig $ withUrl "http://127.0.0.1:8080"
            void (assertRight (parseConfig $ withUrl "https://forge.test/"))
        , testCase "token-from refuses an empty list and unknown origins" $ do
            _ <- assertLeft $ parseConfig $ withHost "token-from = []"
            errs <- assertLeft $ parseConfig $ withHost "token-from = [\"keyring\"]"
            assertContains "keyring" $ T.unlines errs
        , testCase "a repository must be owner/name" $ do
            _ <- assertLeft $ parseConfig $ T.replace "fork = \"o/f\"" "fork = \"of\"" minimal
            void (assertLeft (parseConfig $ T.replace "fork = \"o/f\"" "fork = \"o/f/x\"" minimal))
        ]
  where
    repo :: Text -> RepoRef
    repo = either (error . T.unpack) id . parseRepoRef


-- | A valid file with only the required keys.
minimal :: Text
minimal =
    T.unlines
        [ "[host]"
        , "id = \"h\""
        , "url = \"https://forge.test\""
        , "token-env = \"T\""
        , "[repos]"
        , "upstream = \"o/u\""
        , "fork = \"o/f\""
        ]


-- | 'minimal' with one more line in @[host]@.
withHost :: Text -> Text
withHost line = T.replace "token-env = \"T\"" ("token-env = \"T\"\n" <> line) minimal


-- | 'minimal' with another URL.
withUrl :: Text -> Text
withUrl url = T.replace "https://forge.test" url minimal
