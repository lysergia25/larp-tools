-- | The command line.
module LarpTools.CliTest
    ( tests
    ) where

import Control.Monad (void)
import Data.Maybe (isJust)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.List.NonEmpty (NonEmpty (..))
import LarpTools.Assert (assertLeft, assertRight)

import Data.Text qualified as T

import LarpTools.Cli
    ( Command (..)
    , CommentOptions (..)
    , DoctorScope (..)
    , FetchBaseOptions (..)
    , Invocation (..)
    , Parsed (..)
    , PullOpenOptions (..)
    , PullReadyOptions (..)
    , ReleaseAction (..)
    , ReleaseOptions (..)
    , ReviewDismissOptions (..)
    , ReviewPostOptions (..)
    , ReviewRequestOptions (..)
    , WatchOptions (..)
    , parseArgs
    , parseTime
    )
import LarpTools.Forge.Release (ReleaseId (..))
import LarpTools.Forge.Review (ReviewEvent (..), ReviewId (..))
import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), HostId (..), Login (..), Tag (..), renderRepoRef, renderSha, renderShaPrefix)
import LarpTools.Log (Verbosity (..))
import LarpTools.Release.Spec (AssetKind (..))


tests :: TestTree
tests =
    testGroup
        "Cli"
        [ testCase "doctor with its options" $ do
            parsed <- assertRight $ parseArgs ["doctor", "--config", "x.toml", "--verbose", "--host", "k"]
            parsed
                @?= Run
                    Invocation
                        { configFile = Just "x.toml"
                        , selectedHost = Just $ HostId "k"
                        , verbosity = Verbose
                        , command = Doctor SelectedHost
                        }
        , testCase "doctor with defaults" $ do
            parsed <- assertRight $ parseArgs ["doctor"]
            parsed
                @?= Run
                    Invocation
                        { configFile = Nothing
                        , selectedHost = Nothing
                        , verbosity = Quiet
                        , command = Doctor SelectedHost
                        }
        , testCase "doctor --all-hosts; with --host it is a usage error" $ do
            parsed <- assertRight $ parseArgs ["doctor", "--all-hosts"]
            (.command) <$> invocationOf parsed @?= Just (Doctor AllHosts)
            void (assertLeft (parseArgs ["doctor", "--all-hosts", "--host", "k"]))
        , testCase "watch with its options and thread numbers" $ do
            parsed <- assertRight $ parseArgs ["watch", "--wait", "300", "--watchlist", "w.txt", "--since", "2026-12-08T11:05:00+01:00", "1783", "12"]
            (.command) <$> invocationOf parsed
                @?= Just
                    ( Watch
                        WatchOptions
                            { waitSeconds = Just 300
                            , watchlistFile = Just "w.txt"
                            , sinceTime = parseTime "2026-12-08T10:05:00Z"
                            , extra = [ForgeNumber 1783, ForgeNumber 12]
                            }
                    )
            bare <- assertRight $ parseArgs ["watch"]
            (.command) <$> invocationOf bare @?= Just (Watch $ WatchOptions Nothing Nothing Nothing [])
        , testCase "watch refuses a zero wait, a bad time and a thread that is not a number" $ do
            _ <- assertLeft $ parseArgs ["watch", "--wait", "0"]
            _ <- assertLeft $ parseArgs ["watch", "--since", "yesterday"]
            void (assertLeft (parseArgs ["watch", "12x"]))
        , testCase "times with Z and with an offset" $ do
            parseTime "2026-12-08T11:05:00+01:00" @?= parseTime "2026-12-08T10:05:00Z"
            isJust (parseTime "2026-12-08T10:05:00Z") @?= True
            parseTime "2026-12-08" @?= Nothing
        , testCase "review post: post-review.sh's arguments, in its order" $ do
            parsed <- assertRight $ parseArgs ["review", "post", "--seen-after", "2026-12-08T10:05:00Z", "--dry-run", "--allow", "a.log", "7", "APPROVE", "abcdef1", "body.md", "c.json"]
            case (.command) <$> invocationOf parsed of
                Just (ReviewPost o) -> do
                    (o.number, o.event, o.bodyFile, o.commentsFile, o.dryRun, o.allow)
                        @?= (ForgeNumber 7, Approve, "body.md", Just "c.json", True, Just "a.log")
                    o.seenAfter @?= parseTime "2026-12-08T10:05:00Z"
                    renderShaPrefix o.expectedHead @?= "abcdef1"
                other -> assertFailure $ "expected review post, got " <> show other
            bare <- assertRight $ parseArgs ["review", "post", "7", "COMMENT", "abcdef1", "body.md"]
            case (.command) <$> invocationOf bare of
                Just (ReviewPost o) -> (o.commentsFile, o.seenAfter, o.dryRun) @?= (Nothing, Nothing, False)
                other -> assertFailure $ "expected review post, got " <> show other
        , testCase "post-review-bad-args (the arguments' part)" $
            mapM_
                (assertLeft . parseArgs . (["review", "post"] <>))
                [ ["7", "SHOUT", "abcdef1", "body.md"]
                , ["7", "COMMENT", "abcdef", "body.md"]
                , ["7", "COMMENT"]
                , ["x7", "COMMENT", "abcdef1", "body.md"]
                , ["7", "COMMENT", "abcdef1", "body.md", "c.json", "extra"]
                , ["--seen-after", "not-a-time", "7", "COMMENT", "abcdef1", "body.md"]
                , ["--seen-after"]
                , []
                ]
        , testCase "fetch-base: the tag, the folder, --only and --upstream" $ do
            parsed <- assertRight $ parseArgs ["fetch-base", "--into", "/tmp/x", "--only", "update", "--upstream", "o/u", "--host", "k", "v1.3.1-linux-rc.3"]
            case (.command) <$> invocationOf parsed of
                Just (FetchBase o) -> (o.tag, o.into, o.kinds, renderRepoRef <$> o.upstreamGuard) @?= (Tag "v1.3.1-linux-rc.3", "/tmp/x", UpdateZip :| [], Just "o/u")
                other -> assertFailure $ "expected fetch-base, got " <> show other
            bare <- assertRight $ parseArgs ["fetch-base", "--into", "d", "v1"]
            case (.command) <$> invocationOf bare of
                Just (FetchBase o) -> (o.kinds, o.upstreamGuard) @?= (FullZip :| [UpdateZip], Nothing)
                other -> assertFailure $ "expected fetch-base, got " <> show other
        , testCase "fetch-base refuses no folder, no tag, two tags, a bad --only and a bad --upstream" $
            mapM_
                (assertLeft . parseArgs . ("fetch-base" :))
                [ ["v1"]
                , ["--into", "d"]
                , ["--into", "d", "v1", "v2"]
                , ["--into", "d", "--only", "both", "v1"]
                , ["--into", "d", "--upstream", "nope", "v1"]
                ]
        , testCase "release create, update and verify, each with what it takes" $ do
            let common' = ["--tag", "t", "--title", "T", "--body", "n.md", "--zip", "z.zip", "--commit", sha]
            create <- assertRight $ parseArgs $ ["release", "create", "--target", "play-1", "--fork", "o/f"] <> common'
            case (.command) <$> invocationOf create of
                Just (Release (CreateAction b) o) -> (b, o.tag, o.title, o.bodyFile, o.zipFile, renderRepoRef <$> o.forkGuard) @?= (BranchName "play-1", Tag "t", "T", "n.md", "z.zip", Just "o/f")
                other -> assertFailure $ "expected release create, got " <> show other
            update <- assertRight $ parseArgs $ ["release", "update", "--target", "play-1", "--repo", "/r", "--release-id", "482"] <> common'
            case (.command) <$> invocationOf update of
                Just (Release (UpdateAction b r i) _) -> (b, r, i) @?= (BranchName "play-1", "/r", Just $ ReleaseId 482)
                other -> assertFailure $ "expected release update, got " <> show other
            verify <- assertRight $ parseArgs $ ["release", "verify"] <> common'
            case (.command) <$> invocationOf verify of
                Just (Release VerifyAction o) -> renderSha o.commit @?= T.pack sha
                other -> assertFailure $ "expected release verify, got " <> show other
        , testCase "release refuses a missing flag, a flag of another command, a short commit, and no command" $ do
            let common' = ["--tag", "t", "--title", "T", "--body", "n.md", "--zip", "z.zip", "--commit", sha]
            mapM_
                (assertLeft . parseArgs . ("release" :))
                [ ["create"] <> common'
                , ["create", "--target", "p"] <> drop 2 common'
                , ["create", "--target", "p", "--repo", "/r"] <> common'
                , ["update", "--target", "p"] <> common'
                , ["update", "--repo", "/r"] <> common'
                , ["update", "--target", "p", "--repo", "/r", "--release-id", "0"] <> common'
                , ["verify", "--target", "p"] <> common'
                , ["verify", "--tag", "t", "--title", "T", "--body", "n.md", "--zip", "z.zip", "--commit", "abcdef1"]
                , []
                ]
            void $ assertRight $ parseArgs $ ["release", "verify"] <> common'
        , testCase "review alone is a usage error" $
            void (assertLeft (parseArgs ["review"]))
        , testCase "pr open with its flags; pr ready with a number" $ do
            opened <- assertRight $ parseArgs ["pr", "open", "--head", "me/topic", "--base", "main", "--title", "Fix it", "--body", "b.md", "--commit", sha, "--draft", "--dry-run"]
            case (.command) <$> invocationOf opened of
                Just (PullOpen o) -> do
                    (o.headBranch, o.base, o.title, o.bodyFile, o.draft, o.dryRun) @?= (BranchName "me/topic", BranchName "main", "Fix it", "b.md", True, True)
                    renderSha o.commit @?= T.pack sha
                other -> assertFailure $ "expected pr open, got " <> show other
            plain <- assertRight $ parseArgs ["pr", "open", "--head", "h", "--base", "main", "--title", "T", "--body", "b.md", "--commit", sha]
            case (.command) <$> invocationOf plain of
                Just (PullOpen o) -> (o.draft, o.dryRun) @?= (False, False)
                other -> assertFailure $ show other
            readied <- assertRight $ parseArgs ["pr", "ready", "4887", "--dry-run"]
            ((.command) <$> invocationOf readied) @?= Just (PullReady PullReadyOptions {number = ForgeNumber 4887, dryRun = True})
        , testCase "pr refuses a missing flag, a short commit, a flag of the other command, and no command" $
            mapM_
                (assertLeft . parseArgs)
                [ ["pr", "open", "--head", "h", "--base", "main", "--title", "T", "--body", "b.md"]
                , ["pr", "open", "--head", "h", "--base", "main", "--title", "T", "--body", "b.md", "--commit", "4b250ee"]
                , ["pr", "open", "--head", "h", "--base", "main", "--title", "T", "--body", "b.md", "--commit", sha, "12"]
                , ["pr", "ready", "12", "--draft"]
                , ["pr", "ready", "12", "--title", "T"]
                , ["pr", "ready"]
                , ["pr", "ready", "x"]
                , ["pr"]
                ]
        , testCase "comment: the number, the body, --seen-after, --dry-run" $ do
            parsed <- assertRight $ parseArgs ["comment", "--body", "c.md", "--seen-after", "2026-12-08T10:05:00Z", "--dry-run", "4021"]
            case (.command) <$> invocationOf parsed of
                Just (CommentPost o) -> do
                    (o.number, o.bodyFile, o.dryRun) @?= (ForgeNumber 4021, "c.md", True)
                    o.seenAfter @?= parseTime "2026-12-08T10:05:00Z"
                other -> assertFailure $ show other
            mapM_ (assertLeft . parseArgs) [["comment", "4021"], ["comment", "--body", "c.md"], ["comment", "--body", "c.md", "1", "2"]]
        , testCase "review request and review dismiss" $ do
            requested <- assertRight $ parseArgs ["review", "request", "--dismissed-by-push", "12", "alice", "bob"]
            ((.command) <$> invocationOf requested)
                @?= Just (ReviewRequest ReviewRequestOptions {number = ForgeNumber 12, users = Login "alice" :| [Login "bob"], dismissedByPush = True, dryRun = False})
            dismissed <- assertRight $ parseArgs ["review", "dismiss", "--message", "m.md", "12", "6495", "--dry-run"]
            ((.command) <$> invocationOf dismissed)
                @?= Just (ReviewDismiss ReviewDismissOptions {number = ForgeNumber 12, review = ReviewId 6495, messageFile = "m.md", dryRun = True})
            mapM_
                (assertLeft . parseArgs)
                [["review", "request", "12"], ["review", "dismiss", "12", "6495"], ["review", "dismiss", "--message", "m", "12"]]
        , testCase "no command and an unknown command are usage errors" $ do
            _ <- assertLeft $ parseArgs []
            void (assertLeft (parseArgs ["bogus"]))
        , testCase "help and version print instead of running" $ do
            help <- assertRight $ parseArgs ["--help"]
            version <- assertRight $ parseArgs ["--version"]
            (isText help, isText version) @?= (True, True)
        ]
  where
    sha = "4b250ee1167782a43c786007a7c2f1b1d223764e"
    invocationOf = \case
        Run invocation -> Just invocation
        ShowText _ -> Nothing
    isText = \case
        ShowText _ -> True
        Run _ -> False
