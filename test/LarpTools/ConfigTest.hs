{- | The config file: the example parses, the first single-host shape still
does, hosts are selected by id with the default as fallback, and each
validation refuses what it should with the same file otherwise valid (the
positive control).
-}
module LarpTools.ConfigTest
    ( tests
    ) where

import Control.Monad (void)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Config
    ( Config (..)
    , ConfigError (..)
    , CpuConfig (..)
    , HostConfig (..)
    , PublishConfig (..)
    , Repos (..)
    , ReviewConfig (..)
    , ShaderConfig (..)
    , defaultHostId
    , defaultUserAgent
    , describeConfigError
    , hostList
    , minimumSpacing
    , mkHosts
    , parseConfig
    , requirePrivacyTerms
    , selectHost
    , spacingSeconds
    )
import LarpTools.Config.Token (EnvVar (..), GhAccount (..), TokenOrigin (..), TokenSource (..))
import LarpTools.Cpu.CoreChoice (CoreChoice (..), renderCoreChoice)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Types
    ( BranchName (..)
    , HostId (..)
    , Login (..)
    , RepoRef
    , parseRepoRef
    , renderBaseUrl
    , renderUserAgent
    )
import LarpTools.Publish.Numbers (mkNumberShift, noShift)
import LarpTools.Review.Privacy (renderTerm)


tests :: TestTree
tests =
    testGroup
        "Config"
        [ testCase "the example config parses to its values" $ do
            text <- T.readFile "config.example.toml"
            config <- assertRight $ parseConfig text
            defaultHostId config.hosts @?= HostId "exzotik"
            fmap (.hostId) (hostList config.hosts) @?= HostId "exzotik" :| [HostId "github", HostId "gtahub"]
            exzotik <- assertRight $ selectHost Nothing config.hosts
            exzotik.hostId @?= HostId "exzotik"
            renderBaseUrl exzotik.baseUrl @?= "https://larp.exzotikfruit.com"
            exzotik.forge @?= Forgejo
            exzotik.tokenSource @?= FromEnvVar (EnvVar "LARP_TOKEN") (FromEnv :| [FromZshrcLocal])
            exzotik.userAgent @?= defaultUserAgent
            exzotik.spacing @?= minimumSpacing
            exzotik.repos.upstream @?= repo "larpcity/larp"
            exzotik.repos.fork @?= repo "user01/larp"
            gtahub <- assertRight $ selectHost (Just $ HostId "gtahub") config.hosts
            renderBaseUrl gtahub.baseUrl @?= "https://git.gtahub.st"
            gtahub.tokenSource @?= FromEnvVar (EnvVar "GTAHUB_TOKEN") (FromEnv :| [FromZshrcLocal])
            githubHost <- assertRight $ selectHost (Just $ HostId "github") config.hosts
            githubHost.forge @?= GitHub
            githubHost.tokenSource @?= FromGh GhAccount {hostname = "github.com", user = "lysergia25"}
            githubHost.repos.fork @?= repo "lysergia25/larp"
            githubHost.gitUser @?= Login "lysergia25"
            gtahub.repos.upstream @?= repo "gamingwithhomie69/larpcity"
            gtahub.repos.fork @?= repo "Lysergia/larpcity"
            exzotik.forkRemote @?= Just "exzotik"
            exzotik.numberShift @?= noShift
            gtahub.numberShift @?= either error id (mkNumberShift 4065 1)
            publish <- maybe (assertFailure "no [publish]") pure config.publish
            publish.playBranch @?= BranchName "user01/play"
            publish.branchOwner @?= "user01"
            publish.publicTextTerms @?= []
        , testCase "the first single-host shape reads as one host that is the default" $ do
            text <- T.readFile "test/fixtures/config-single-host.toml"
            config <- assertRight $ parseConfig text
            fmap (.hostId) (hostList config.hosts) @?= HostId "exzotik" :| []
            host <- assertRight $ selectHost Nothing config.hosts
            host.hostId @?= HostId "exzotik"
            host.repos.fork @?= repo "user01/larp"
            void (assertRight (selectHost (Just $ HostId "exzotik") config.hosts))
        , testCase "[publish]: absolute paths only; a bad number-shift and an unknown key are refused" $ do
            text <- T.readFile "config.example.toml"
            assertLeft (parseConfig $ T.replace "repo = \"/path/to/larp\"" "repo = \"larp\"" text) >>= assertContains "not an absolute path: larp" . T.unlines
            assertLeft (parseConfig $ T.replace "number-shift = { from = 4065, by = 1 }" "number-shift = { from = 4065, by = 0 }" text) >>= assertContains "number-shift" . T.unlines
            assertLeft (parseConfig $ T.replace "number-shift = { from = 4065, by = 1 }" "number-shift = { from = -1, by = 1 }" text) >>= assertContains "number-shift" . T.unlines
            assertLeft (parseConfig $ T.replace "branch-owner = \"user01\"" "branch-owner = \"user01\"\nplay = 1" text) >>= assertContains "play" . T.unlines
            withTerms <- assertRight $ parseConfig $ T.replace "# public-text-terms = [\"Private/\"]" "public-text-terms = [\"Private/\"]\nplay-branch = \"me/play\"" text
            fmap (map renderTerm . (.publicTextTerms)) withTerms.publish @?= Just ["Private/"]
            fmap (.playBranch) withTerms.publish @?= Just (BranchName "me/play")
        , testCase "the privacy terms a posting command needs: the [review] table's, else an error that names it" $ do
            text <- T.readFile "config.example.toml"
            config <- assertRight $ parseConfig text
            terms <- assertRight $ requirePrivacyTerms config
            map renderTerm (toList terms) @?= ["Private/", "/home/", "Co-Authored-By", ".secret\\b"]
            failure <- assertLeft $ requirePrivacyTerms config {review = Nothing}
            failure @?= NoPrivacyTerms
            assertContains "[review] privacy-terms" $ describeConfigError failure
        , testCase "both shapes at once are refused" $ do
            single <- T.readFile "test/fixtures/config-single-host.toml"
            errs <- assertLeft $ parseConfig $ single <> T.unlines ["[hosts.x]", "url = \"https://x.test\""]
            assertContains "hosts" $ T.unlines errs
        , testCase "an unknown --host is refused, listing the known hosts" $ do
            config <- assertRight $ parseConfig twoHosts
            err <- assertLeft $ selectHost (Just $ HostId "nope") config.hosts
            err @?= UnknownHost (HostId "nope") [HostId "h", HostId "k"]
            assertContains "known hosts: h, k" $ describeConfigError err
            picked <- assertRight $ selectHost (Just $ HostId "k") config.hosts
            picked.repos.fork @?= repo "o/k"
            byDefault <- assertRight $ selectHost Nothing config.hosts
            byDefault.hostId @?= HostId "h"
        , testCase "a default-host that names no host is refused; a missing one too" $ do
            errs <- assertLeft $ parseConfig $ T.replace "default-host = \"h\"" "default-host = \"z\"" minimal
            assertContains "default-host z is not a host" $ T.unlines errs
            void (assertLeft (parseConfig $ T.replace "default-host = \"h\"" "" minimal))
        , testCase "mkHosts refuses one id twice; distinct ids pass (control)" $ do
            config <- assertRight $ parseConfig twoHosts
            let h :| rest = hostList config.hosts
            errs <- assertLeft $ mkHosts (h :| [h]) h.hostId
            assertContains "given twice" errs
            void (assertRight (mkHosts (h :| rest) h.hostId))
        , testCase "[review] privacy-terms: read in order; empty, or a bad term, refused" $ do
            config <- assertRight $ parseConfig $ minimal <> "[review]\nprivacy-terms = [\"Private/\", \".dat\\\\b\"]\n"
            fmap (map renderTerm . toList . (.privacyTerms)) config.review @?= Just ["Private/", ".dat\\b"]
            void (assertRight (parseConfig minimal)) >> (((.review) <$> parseConfig minimal) @?= Right Nothing)
            _ <- assertLeft $ parseConfig $ minimal <> "[review]\nprivacy-terms = []\n"
            _ <- assertLeft $ parseConfig $ minimal <> "[review]\nprivacy-terms = [\"\"]\n"
            errs <- assertLeft $ parseConfig $ minimal <> "[review]\nprivacy-terms = [\"a\"]\nother = 1\n"
            assertContains "other" $ T.unlines errs
        , testCase "[shader] and [cpu]: absolute paths, a core choice; unknown keys refused" $ do
            config <- assertRight $ parseConfig $ minimal <> "[shader]\nfile = \"/t/shaders.rpf\"\nrepo = \"/t/larp\"\n[cpu]\ndefault = \"16-31\"\ngame-running = \"/t/game-running.sh\"\n"
            config.shader @?= Just (ShaderConfig (Just "/t/shaders.rpf") (Just "/t/larp"))
            (renderCoreChoice . (.defaultCores) <$> config.cpu) @?= Just "16-31"
            ((.gameRunning) =<< config.cpu) @?= Just "/t/game-running.sh"
            -- each key optional: auto and no check by default
            bare <- assertRight $ parseConfig $ minimal <> "[shader]\n[cpu]\n"
            bare.cpu @?= Just (CpuConfig AutoCores Nothing)
            bare.shader @?= Just (ShaderConfig Nothing Nothing)
            assertLeft (parseConfig $ minimal <> "[shader]\nfile = \"shaders.rpf\"\n") >>= assertContains "not an absolute path" . T.unlines
            assertLeft (parseConfig $ minimal <> "[cpu]\ndefault = \"p-cores\"\n") >>= assertContains "auto, all, e" . T.unlines
            assertLeft (parseConfig $ minimal <> "[cpu]\nthreads = 4\n") >>= assertContains "threads" . T.unlines
            -- and the example's tables read
            example <- T.readFile "config.example.toml" >>= assertRight . parseConfig
            ((.defaultCores) <$> example.cpu) @?= Just AutoCores
        , testCase "the minimal config parses (positive control for the refusals)" $
            void (assertRight (parseConfig minimal))
        , testCase "an unknown key is refused, naming it" $ do
            errs <- assertLeft $ parseConfig $ withHost "typo = 1"
            assertContains "typo" $ T.unlines errs
        , testCase "a user agent that is not larp-tools/<version> is refused" $ do
            mapM_
                (\ua -> assertLeft $ parseConfig $ withHost $ "user-agent = \"" <> ua <> "\"")
                ["Mozilla/5.0", "curl/8.0", "larp-tools/", "larp-tools/1 (Mozilla compatible)", "larp-tools/1 curl"]
            host <- onlyHost $ withHost "user-agent = \"larp-tools/0.2\""
            renderUserAgent host.userAgent @?= "larp-tools/0.2"
        , testCase "the default user agent is larp-tools/<version>" $
            assertContains "larp-tools/0." $
                renderUserAgent defaultUserAgent
        , testCase "spacing below 300 ms is refused; 300 ms is accepted" $ do
            errs <- assertLeft $ parseConfig $ withHost "spacing-ms = 299"
            assertContains "spacing-ms" $ T.unlines errs
            host <- onlyHost $ withHost "spacing-ms = 300"
            spacingSeconds host.spacing @?= 0.3
        , testCase "plain http is refused except on a loopback host" $ do
            _ <- assertLeft $ parseConfig $ withUrl "http://forge.test"
            _ <- assertLeft $ parseConfig $ withUrl "https://forge.test/sub"
            _ <- assertRight $ parseConfig $ withUrl "http://127.0.0.1:8080"
            void (assertRight (parseConfig $ withUrl "https://forge.test/"))
        , testCase "a host's token source is one of token-env or gh-user, gh only on github" $ do
            -- positive controls: each source alone
            envHost <- onlyHost minimal
            envHost.forge @?= Forgejo
            envHost.tokenSource @?= FromEnvVar (EnvVar "T") (FromEnv :| [])
            ghHost <- onlyHost github
            ghHost.forge @?= GitHub
            ghHost.tokenSource @?= FromGh GhAccount {hostname = "forge.test", user = "me"}
            -- both, neither, gh on a forgejo host, token-from with gh-user
            assertLeft (parseConfig $ T.replace "gh-user = \"me\"" "gh-user = \"me\"\ntoken-env = \"T\"" github) >>= assertContains "not both" . T.unlines
            assertLeft (parseConfig $ T.replace "gh-user = \"me\"" "" github) >>= assertContains "give token-env" . T.unlines
            assertLeft (parseConfig $ T.replace "kind = \"github\"" "kind = \"forgejo\"" github) >>= assertContains "only a github host" . T.unlines
            assertLeft (parseConfig $ T.replace "gh-user = \"me\"" "gh-user = \"me\"\ntoken-from = [\"env\"]" github) >>= assertContains "token-from goes with token-env" . T.unlines
            assertLeft (parseConfig $ T.replace "gh-user = \"me\"" "gh-user = \"m e\"" github) >>= assertContains "gh-user: not a user name" . T.unlines
            assertLeft (parseConfig $ T.replace "kind = \"github\"" "kind = \"gitlab\"" github) >>= assertContains "kind" . T.unlines
            -- a github host may still read a variable
            envOnGithub <- onlyHost $ T.replace "gh-user = \"me\"" "token-env = \"GH\"" github
            envOnGithub.tokenSource @?= FromEnvVar (EnvVar "GH") (FromEnv :| [])
        , testCase "token-from refuses an empty list and unknown origins" $ do
            _ <- assertLeft $ parseConfig $ withHost "token-from = []"
            errs <- assertLeft $ parseConfig $ withHost "token-from = [\"keyring\"]"
            assertContains "keyring" $ T.unlines errs
        , testCase "git-user: the fork's owner by default; given, it wins; a bad name is refused" $ do
            host <- onlyHost minimal
            host.gitUser @?= Login "o"
            given <- onlyHost $ withHost "git-user = \"Someone.Else_1\""
            given.gitUser @?= Login "Someone.Else_1"
            void (assertLeft (parseConfig $ withHost "git-user = \"a b\""))
        , testCase "a repository must be owner/name" $ do
            _ <- assertLeft $ parseConfig $ T.replace "fork = \"o/f\"" "fork = \"of\"" minimal
            void (assertLeft (parseConfig $ T.replace "fork = \"o/f\"" "fork = \"o/f/x\"" minimal))
        ]


repo :: Text -> RepoRef
repo = either (error . T.unpack) id . parseRepoRef


-- | The default host of a file that must parse.
onlyHost :: Text -> IO HostConfig
onlyHost text = do
    config <- assertRight $ parseConfig text
    assertRight $ selectHost Nothing config.hosts


-- | A valid file with only the required keys.
minimal :: Text
minimal =
    T.unlines
        [ "default-host = \"h\""
        , "[hosts.h]"
        , "url = \"https://forge.test\""
        , "token-env = \"T\""
        , "[hosts.h.repos]"
        , "upstream = \"o/u\""
        , "fork = \"o/f\""
        ]


-- | 'minimal' as a GitHub host whose token gh holds.
github :: Text
github = T.replace "token-env = \"T\"" "kind = \"github\"\ngh-user = \"me\"" minimal


-- | 'minimal' and a second host, @k@.
twoHosts :: Text
twoHosts =
    minimal
        <> T.unlines
            [ "[hosts.k]"
            , "url = \"https://other.test\""
            , "token-env = \"K\""
            , "[hosts.k.repos]"
            , "upstream = \"o/u\""
            , "fork = \"o/k\""
            ]


-- | 'minimal' with one more line in @[host]@.
withHost :: Text -> Text
withHost line = T.replace "token-env = \"T\"" ("token-env = \"T\"\n" <> line) minimal


-- | 'minimal' with another URL.
withUrl :: Text -> Text
withUrl url = T.replace "https://forge.test" url minimal
