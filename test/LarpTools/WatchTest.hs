{- | @watch@. The pure layer (watchlist, window, polling plan, head rule,
news, conflicts, waking, state file) is tested without fakes; the old
@pr-watch.sh@ and @pr-wait.sh@ tests are ported by name as scenarios on
the fake forge; waits run on the fake forge, check after check, keeping
the state each check chose; and one check runs through the real
interpreters on the local server, against the fake on the same fixtures.
-}
module LarpTools.WatchTest
    ( tests
    ) where

import Control.Monad (forM_)
import Data.Aeson (Value, eitherDecode)
import Data.Aeson.Types (Parser, parseEither)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Effectful (Eff, runEff, runPureEff)
import Effectful.State.Static.Local (State)
import Hedgehog (forAll, property, (===))
import Network.HTTP.Types (status200, status404)
import Numeric.Natural (Natural)
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Control.Monad.Trans.State.Strict qualified as S
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertLeft, assertNotContains, assertPlainAscii, assertRight, notPlainAscii)
import LarpTools.Build (entry, fullSha, lineComment, minutes, pull, reviewBy, thread, upstream, utc)
import LarpTools.Colour (PaletteColour (..))
import LarpTools.ColourAssert (assertColoured, assertUncoloured)
import LarpTools.Fake
    ( FakeCall (..)
    , World (..)
    , emptyWorld
    , onGitHub
    , runFake
    , runIssuesFake
    , runLogCollect
    , runPullsFake
    , runReviewsFake
    , runServerFake
    , runTimelineFake
    )
import LarpTools.Fixture (Recorded (..), fixtureFile, jsonReply, testClient, testToken, withFixture)
import LarpTools.Forge.Effect.Issues (runIssuesHttp)
import LarpTools.Forge.Effect.Pulls (runPullsHttp)
import LarpTools.Forge.Effect.Reviews (runReviewsHttp)
import LarpTools.Forge.Effect.Server (runServerHttp)
import LarpTools.Forge.Effect.Timeline (runTimelineHttp)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Issue (Thread (..), ThreadKind (..), ThreadState (..))
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Pull (MergeState (..), MergeStatus (..), PrState (..), PullRequest (..), Readiness (..), ReviewDecision (..))
import LarpTools.Forge.Review (PostedLine (..), Review (..), ReviewId (..), ReviewState (..))
import LarpTools.Forge.Timeline (Push (..), TimelineEntry, TimelineEvent (..), TimelineId (..))
import LarpTools.Forge.Transport (Transport (..), TransportProblem (..))
import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), HostId (..), Login (..), RepoRef, Sha, apiPath, mkShaPrefix, renderShaPrefix)
import LarpTools.Forge.Wire (decodePull, decodeReview, decodeReviewComment, decodeThread, decodeTimelineEntry)
import LarpTools.Styled (plainText)
import LarpTools.Watch
    ( Activity (..)
    , Actor (..)
    , Checked (..)
    , HeadBase (..)
    , HeadWhy (..)
    , LineRef (..)
    , MergeLine (..)
    , Mergeability (..)
    , ReadinessChange (..)
    , ReadinessLine (..)
    , StateChange (..)
    , ThreadNews (..)
    , Waiting (..)
    , WatchError (..)
    , WatchInput (..)
    , WatchItem (..)
    , WatchReport (..)
    , WatchlistEntry (..)
    , Whose (..)
    , conflictSet
    , headCheck
    , parseWatchlist
    , pollPlan
    , readinessLines
    , renderWatch
    , retryDelay
    , transientWatchError
    , waitForNews
    , wakes
    , watchExitCode
    , watchOnce
    , windowStart
    )
import LarpTools.Watch.State
    ( SeenKey (..)
    , WatchState (..)
    , decodeState
    , emptyState
    , encodeState
    , isSeen
    , loadState
    , markSeen
    , saveState
    , seenLimit
    , stateVersion
    )
import LarpTools.Watch.Wake (Wake (..), parseWake, renderWake)


tests :: TestTree
tests =
    testGroup
        "Watch"
        [ pureLayer
        , stateFile
        , ported
        , scenarios
        , waking
        , deciding
        , throughTheServer
        ]


pureLayer :: TestTree
pureLayer =
    testGroup
        "pure"
        [ testCase "a watchlist: numbers first, notes after, a note's sha found; comments and blanks skipped" $ do
            let entries =
                    parseWatchlist $
                        T.unlines
                            [ "# reviewed by us"
                            , "1783 reviewed 2026-12-06"
                            , ""
                            , "1830 approved b0434257 2026-12-06 (someone)"
                            , "12 approved (dd62ac0e) 2026-12-07"
                            , "13 short abc1234 sha"
                            , "not-a-number 99"
                            ]
            map (.number) entries @?= map ForgeNumber [1783, 1830, 12, 13]
            map (fmap prefixText . (.noteSha)) entries @?= [Nothing, Just "b0434257", Just "dd62ac0e", Nothing]
        , testCase "the window starts at --since, else the last check, else a day back" $ do
            let input = baseInput {now = utc 12 0}
            windowStart input emptyState @?= minutes (-(24 * 60)) (utc 12 0)
            windowStart input emptyState {since = Just $ utc 9 0, seen = mempty} @?= utc 9 0
            windowStart input {sinceOverride = Just $ utc 3 0} emptyState {since = Just $ utc 9 0, seen = mempty} @?= utc 3 0
        , testCase "only watched threads the forge lists as updated are polled" $ do
            let open = [pull 5 "me" Open (fullSha "aa") True, pull 6 "me" Open (fullSha "aa") True]
                updated =
                    [ thread 6 "me" PullThread ThreadOpen (utc 10 0)
                    , thread 7 "me" PullThread ThreadClosed (utc 10 0)
                    , thread 8 "someone" PullThread ThreadOpen (utc 10 0)
                    , thread 1783 "someone" IssueThread ThreadOpen (utc 10 0)
                    , thread 1784 "someone" IssueThread ThreadOpen (utc 10 0)
                    ]
                input = baseInput {watchlist = [WatchlistEntry (ForgeNumber 1783) Nothing, WatchlistEntry (ForgeNumber 1785) Nothing]}
                (watched, polled) = pollPlan input open updated
            watched @?= map ForgeNumber [5, 6, 7, 1783, 1785]
            map (.number) polled @?= map ForgeNumber [6, 7, 1783]
        , testCase "the head rule: our CR or approval's commit, else the note's sha" $ do
            let note = [WatchlistEntry (ForgeNumber 1) $ Just noteSha]
                noteSha = either (error . T.unpack) id $ mkShaPrefix "9a9b665c"
                cr = reviewBy 1 "me" ChangesRequested (Just $ fullSha "aa") (utc 1 0)
                commented = reviewBy 2 "me" Commented (Just $ fullSha "bb") (utc 1 0)
            headCheck [] (ForgeNumber 1) (Just cr) @?= Just (ReviewBase $ fullSha "aa", SinceOurReview ChangesRequested)
            headCheck note (ForgeNumber 1) (Just cr {commit = Nothing}) @?= Just (NoteBase noteSha, SinceNoteSha)
            headCheck [] (ForgeNumber 1) (Just commented) @?= Nothing
            headCheck note (ForgeNumber 1) (Just commented) @?= Just (ReviewBase $ fullSha "bb", SinceOurReview Commented)
            headCheck note (ForgeNumber 1) Nothing @?= Just (NoteBase noteSha, SinceNoteSha)
            headCheck [] (ForgeNumber 1) Nothing @?= Nothing
        , testCase "rendering: every line shape the old watcher printed, and pushes" $ do
            let report =
                    WatchReport
                        { since = utc 10 0
                        , watched = map ForgeNumber [5, 7]
                        , threads =
                            [ ThreadNews (ForgeNumber 7) Ours $
                                NewComment (Activity (utc 10 5) (Login "bob") "first\nsecond")
                                    :| [ NewReview ChangesRequested (Activity (utc 10 6) (Login "carol") "no")
                                       , NewLineComment (lineRef "src/a.rs" $ OnNewLine 11) (Activity (utc 10 6) (Login "carol") "here")
                                       , NewLineComment (lineRef "src/a.rs" $ OnOldLine 40) (Activity (utc 10 6) (Login "carol") "gone")
                                       , NewLineComment (lineRef "src/b.rs" OnFile) (Activity (utc 10 6) (Login "carol") "whole")
                                       , NewLineComment (lineRef "src/c.rs" OnUnknownLine) (Activity (utc 10 6) (Login "carol") "somewhere")
                                       , NewPush (utc 10 7) (Them $ Login "dave") Push {forced = True, commits = [fullSha "aa", fullSha "bb"]}
                                       , HeadMoved (ReviewBase $ fullSha "9a9b665c") (fullSha "dd62ac0e") (SinceOurReview Approved)
                                       , StateChanged WasMerged (utc 10 8) (Them $ Login "erin")
                                       , StateChanged WasClosed (utc 10 8) Unnamed
                                       , StateChanged WasReopened (utc 10 9) (Us $ Login "me")
                                       ]
                            ]
                        , merges =
                            [ MergeLine (ForgeNumber 5) (T.replicate 70 "t") (branch "main") Conflicting
                            , MergeLine (ForgeNumber 6) "six" (branch "main") Unknown
                            ]
                        , readiness =
                            Just
                                [ ReadinessLine (ForgeNumber 5) "five" $ DecisionChanged (Just ReviewRequired) (Just ReviewApproved)
                                , ReadinessLine (ForgeNumber 5) "five" $ StatusChanged StatusBlocked StatusClean
                                , ReadinessLine (ForgeNumber 6) "six" $ DecisionChanged Nothing (Just ReviewChangesRequested)
                                ]
                        }
                text = watchText report
            assertPlainAscii text
            mapM_
                (`assertContains` text)
                [ "== #7\n"
                , "comment 2026-12-08T10:05:00Z bob: first second\n"
                , "review 2026-12-08T10:06:00Z carol CHANGES_REQUESTED: no\n"
                , "line 2026-12-08T10:06:00Z carol src/a.rs:11: here\n"
                , "line 2026-12-08T10:06:00Z carol src/a.rs:40 (old): gone\n"
                , "line 2026-12-08T10:06:00Z carol src/b.rs (file): whole\n"
                , "line 2026-12-08T10:06:00Z carol src/c.rs (line unknown): somewhere\n"
                , "push 2026-12-08T10:07:00Z dave: 2 commit(s), forced\n"
                , "head moved 9a9b665c -> dd62ac0e since our APPROVED\n"
                , "state merged 2026-12-08T10:08:00Z by erin\n"
                , "state closed 2026-12-08T10:08:00Z by ?\n"
                , "state reopened 2026-12-08T10:09:00Z by me\n"
                , "== merge readiness\n#5 review decision REVIEW_REQUIRED -> APPROVED: five\n"
                , "#5 merge state BLOCKED -> CLEAN: five\n"
                , "#6 review decision none -> CHANGES_REQUESTED: six\n== merge conflicts\n#5 CONFLICTS with main: " <> T.replicate 60 "t" <> "\n"
                , "#6 mergeability unknown (ask again): six\n"
                ]
            assertColoured Magenta "== #7" $ renderWatch report
            assertColoured Magenta "CONFLICTS" $ renderWatch report
            assertUncoloured "== merge readiness" $ renderWatch report
            assertUncoloured "comment 2026-12-08T10:05:00Z bob" $ renderWatch report
            assertNotContains "nothing new" text
            watchText report {threads = [], merges = [], readiness = Just []}
                @?= "nothing new since 2026-12-08T10:00:00Z (watched: 5 7)\n"
        , testCase "long bodies are cut: 400 characters for comments, 300 for reviews" $ do
            let long = T.replicate 500 "y"
                text =
                    watchText
                        (reportWith [NewComment (Activity (utc 1 0) (Login "a") long), NewReview Commented (Activity (utc 1 0) (Login "a") long)])
            assertPlainAscii text
            assertContains (T.replicate 400 "y" <> "\n") text
            assertNotContains (T.replicate 401 "y") text
            assertContains (T.replicate 300 "y" <> "\n") text
        , testCase "waking: news always; a new conflict only after the first check" $ do
            let quiet = reportWith []
                withConflicts ns = quiet {merges = [MergeLine (ForgeNumber n) "t" (branch "main") Conflicting | n <- ns]}
            wakes WakeOurs Nothing (reportWith [NewComment $ Activity (utc 1 0) (Login "a") "x"]) @?= True
            wakes WakeOurs Nothing (withConflicts [1]) @?= False
            wakes WakeOurs (Just $ Set.fromList [ForgeNumber 1]) (withConflicts [1]) @?= False
            wakes WakeOurs (Just $ Set.fromList [ForgeNumber 1, ForgeNumber 2]) (withConflicts [1]) @?= False
            wakes WakeOurs (Just $ Set.fromList [ForgeNumber 1]) (withConflicts [1, 2]) @?= True
            conflictSet quiet {merges = [MergeLine (ForgeNumber 9) "t" (branch "main") Unknown]} @?= Set.empty
        , testCase "--wake is decisions, ours or all, spelled as parsed" $ do
            map (parseWake . renderWake) [minBound .. maxBound] @?= map Right [minBound .. maxBound]
            assertLeft (parseWake "any") >>= assertContains "decisions, ours or all"
        , testCase "the ASCII check finds what a terminal may not show, and passes our markers" $ do
            map (map snd . notPlainAscii) ["OK \x2713", "\x1F680 shipped", "\x250C\x2500\x2500", "a\tb", "a\r\n"]
                @?= ["\x2713", "\x1F680", "\x250C\x2500\x2500", "\t", "\r"]
            notPlainAscii "== #7\nhead moved 9a9b665c -> dd62ac0e\n[x] ok - ~ ^ `{}`\n" @?= []
        , testCase "every watch failure exits 1" $
            map watchExitCode [WatchApi $ NotFound $ apiPath [], WatchStateUnreadable "x", WatchStateUnwritable "x"]
                @?= [1, 1, 1]
        ]
  where
    prefixText = renderShaPrefix
    lineRef = LineRef


stateFile :: TestTree
stateFile =
    testGroup
        "state"
        [ testProperty "the state file round-trips" $ property $ do
            keys <-
                forAll $
                    Gen.list (Range.linear 0 30) $
                        Gen.choice
                            [ SeenTimeline . TimelineId <$> Gen.integral (Range.linear 0 1000)
                            , SeenReview . ReviewId <$> Gen.integral (Range.linear 0 1000)
                            ]
            heads <- forAll $ Gen.map (Range.linear 0 5) $ ((,) . ForgeNumber <$> Gen.integral (Range.linear 1 9999)) <*> Gen.element [fullSha "aa", fullSha "bb"]
            mergeable <- forAll $ Gen.map (Range.linear 0 5) $ ((,) . ForgeNumber <$> Gen.integral (Range.linear 1 9999)) <*> Gen.bool
            ready <-
                forAll $
                    Gen.map (Range.linear 0 5) $
                        ((,) . ForgeNumber <$> Gen.integral (Range.linear 1 9999))
                            <*> (Readiness <$> Gen.maybe Gen.enumBounded <*> Gen.maybe Gen.enumBounded)
            since <- forAll $ Gen.maybe $ Gen.element [utc 1 0, utc 23 59]
            let state = markSeen keys emptyState {since, reportedHeads = heads, lastMergeable = mergeable, lastReadiness = ready}
            decodeState (encodeState state) === Right state
        , testCase "seen keeps the newest entries, up to the limit, without repeats" $ do
            let keys = map (SeenTimeline . TimelineId) [1 .. fromIntegral seenLimit + 10]
                state = markSeen (keys <> take 3 keys) emptyState
            Seq.length state.seen @?= seenLimit
            isSeen state (SeenTimeline $ TimelineId 1) @?= False
            isSeen state (SeenTimeline $ TimelineId $ fromIntegral seenLimit + 10) @?= True
        , testCase "the file is version 2; a version 1 file reads with no readiness" $ do
            stateVersion @?= 2
            assertBool "writes version 2" $ "\"version\":2" `BS.isInfixOf` LBS.toStrict (encodeState emptyState)
            decodeState "{\"version\":1,\"since\":null,\"seen\":[],\"reported-heads\":{},\"mergeable\":{\"5\":true}}"
                @?= Right emptyState {lastMergeable = Map.fromList [(ForgeNumber 5, True)]}
            decodeState "{\"version\":2,\"since\":null,\"seen\":[],\"reported-heads\":{},\"mergeable\":{},\"readiness\":{\"5\":{\"decision\":\"APPROVED\",\"status\":null}}}"
                @?= Right emptyState {lastReadiness = Map.fromList [(ForgeNumber 5, Readiness (Just ReviewApproved) Nothing)]}
        , testCase "an unknown version or a bad key is refused, naming it" $ do
            errV <- assertLeft $ decodeState "{\"version\":3,\"since\":null,\"seen\":[],\"reported-heads\":{},\"mergeable\":{},\"readiness\":{}}"
            assertContains "version" errV
            errR <- assertLeft $ decodeState "{\"version\":2,\"since\":null,\"seen\":[],\"reported-heads\":{},\"mergeable\":{},\"readiness\":{\"5\":{\"decision\":\"MAYBE\",\"status\":null}}}"
            assertContains "MAYBE" errR
            errK <- assertLeft $ decodeState "{\"version\":1,\"since\":null,\"seen\":[\"comment:1\"],\"reported-heads\":{},\"mergeable\":{}}"
            assertContains "comment:1" errK
        , testCase "a missing file is a first run; save then load gives the state back" $
            withTempDir $ \dir -> do
                let path = dir <> "/sub/watch.json"
                loadState path >>= assertRight >>= (@?= emptyState)
                let state = markSeen [SeenReview $ ReviewId 3] emptyState {since = Just $ utc 1 2, seen = mempty}
                saveState path state >>= assertRight
                loaded <- loadState path >>= assertRight
                loaded @?= state
        , testCase "a file that does not decode is an error, not a first run" $
            withTempDir $ \dir -> do
                let path = dir <> "/watch.json"
                LBS.writeFile path "{not json"
                err <- loadState path >>= assertLeft
                assertContains "watch.json" err
        ]


-- | The old bash tests, by name, on the fake forge.
ported :: TestTree
ported =
    testGroup
        "ported"
        [ testCase "pr-watch-watchlist" $ do
            let world =
                    baseWorld
                        { threads = threadsOf [thread 1783 "someone" PullThread ThreadOpen late]
                        , timelines = timelinesOf [(1783, [entry 1 (Just "t") (utc 10 5) $ CommentAdded "on 1783"])]
                        }
                input = baseInput {watchlist = parseWatchlist "# reviewed by us\n1783 reviewed 2026-12-06\n\n"}
            (report, _, _) <- check world input emptyState
            map (.number) report.threads @?= [ForgeNumber 1783]
            assertContains "== #1783\ncomment 2026-12-08T10:05:00Z t: on 1783" $ watchText report
        , testCase "pr-watch-ignores-bots" $ do
            let world =
                    baseWorld
                        { threads = threadsOf [thread 5 "me" PullThread ThreadOpen late]
                        , timelines =
                            timelinesOf
                                [
                                    ( 5
                                    ,
                                        [ entry 1 (Just "github-actions[bot]") (utc 10 1) $ CommentAdded "summary"
                                        , entry 2 (Just "someone") (utc 10 2) $ CommentAdded "hi"
                                        ]
                                    )
                                ]
                        }
            (report, _, _) <- check world baseInput emptyState
            let text = watchText report
            assertContains "someone: hi" text
            assertNotContains "github-actions" text
        , testCase "pr-watch-only-updated" $ do
            let world =
                    baseWorld
                        { threads = threadsOf [thread 1783 "someone" IssueThread ThreadOpen late]
                        , timelines = timelinesOf [(1783, [entry 1 (Just "x") (utc 10 5) $ CommentAdded "on 1783"])]
                        }
                input = baseInput {watchlist = parseWatchlist "1783 reviewed\n1784 reviewed\n"}
            (report, _, calls) <- check world input emptyState
            map (.number) report.threads @?= [ForgeNumber 1783]
            [n | GotTimeline n _ <- calls] @?= [ForgeNumber 1783]
            [n | ListedReviews n <- calls] @?= []
            [n | GotPull n <- calls] @?= []
        , testGroup "pr-watch-head-moved" headMovedCases
        , testCase "pr-wait" $ do
            let quiet = reportWith []
                news = reportWith [NewComment $ Activity (utc 1 0) (Login "someone") "hi"]
                conflicts ns r = r {merges = [MergeLine (ForgeNumber n) "t" (branch "main") Conflicting | n <- ns]}
                unknown n r = r {merges = [MergeLine (ForgeNumber n) "t" (branch "main") Unknown]}
                (first, checks1, pauses1) = scripted [conflicts [1, 5] quiet, conflicts [1] quiet, conflicts [1] news]
                (second, checks2, pauses2) = scripted [quiet, unknown 9 quiet, conflicts [2] quiet]
            (fmap (not . null . (.threads)) first, checks1, pauses1) @?= (Right True, 3, 2)
            (fmap conflictSet second, checks2, pauses2) @?= (Right $ Set.fromList [ForgeNumber 2], 3, 2)
        , testCase "pr-wait tries a check that cannot reach the host again, and stops on any other failure" $ do
            let quiet = reportWith []
                news = reportWith [NewComment $ Activity (utc 1 0) (Login "someone") "hi"]
                path = apiPath ["user"]
                unreachable = WatchApi . Network path . Transport "forge.example"
                dns = unreachable $ NameNotResolved "Name or service not known"
                refused = unreachable ConnectionRefused
                gateway = WatchApi $ ServerError path 503
                (result, said, pauses) = retried [Left dns, Left refused, Right quiet, Left gateway, Right news]
            -- Positive control: transport and gateway failures are retried,
            -- the count starting over after a check that worked.
            (fmap (not . null . (.threads)) result, said, pauses) @?= (Right True, [(1, dns), (2, refused), (1, gateway)], 1)
            forM_
                [ WatchApi $ Unauthorized path
                , WatchApi $ ServerError path 500
                , WatchApi $ ChallengeBlocked $ HostId "x"
                , unreachable TlsFailed
                , WatchStateUnreadable "bad"
                , WatchStateUnwritable "full"
                ]
                $ \failure -> retried [Left failure, Right news] @?= (Left failure, [], 0)
        , testCase "a retry waits 15 s, doubling, up to the wait or five minutes" $ do
            map (retryDelay 60) [1 .. 7] @?= [15, 30, 60, 120, 240, 300, 300]
            map (retryDelay 600) [5, 6, 7] @?= [240, 480, 600]
            retryDelay 60 10_000 @?= 300
        ]


-- | @t_pr_watch_head_moved@'s world: 7 CR'd at a, now b; 8 CR'd at its
-- head; 11 approved at a (an older CR of ours at b does not count), now b;
-- 9 no review of ours and no sha in its note; 10 no review of ours, note
-- sha a, now b; 12 note sha is the head's prefix; 13 CR'd at a and moved,
-- but not updated since.
headMovedCases :: [TestTree]
headMovedCases =
    [ testCase "pr-watch-head-moved-once" $ do
        (run1, state1, _) <- check headWorld headInput emptyState
        assertContains "== #7\nhead moved 9a9b665c -> dd62ac0e since our CHANGES_REQUESTED\n" $ watchText run1
        -- Run 2: nothing moved; the seen keys are dropped so only the
        -- reported heads can keep the report from repeating.
        (run2, state2, _) <- check headWorld headInput {now = utc 13 0} state1 {seen = mempty}
        assertNotContains "head moved" $ watchText run2
        -- Run 3: 7 moves again.
        let moved = headWorld {pulls = Map.adjust (map $ \p -> if p.number == ForgeNumber 7 then withHead "ee11ff22" p else p) upstream headWorld.pulls}
        (run3, _, _) <- check moved headInput {now = utc 14 0} state2
        assertContains "head moved 9a9b665c -> ee11ff22 since our CHANGES_REQUESTED\n" $ watchText run3
    , testCase "pr-watch-head-unchanged" $ do
        (report, _, _) <- check headWorld headInput emptyState
        assertNotContains "== #8\n" $ watchText report
    , testCase "pr-watch-head-moved-approved" $ do
        (report, _, _) <- check headWorld headInput emptyState
        assertContains "== #11\nhead moved 9a9b665c -> dd62ac0e since our APPROVED\n" $ watchText report
    , testCase "pr-watch-head-moved-note-sha" $ do
        (report, _, _) <- check headWorld headInput emptyState
        let text = watchText report
        assertContains "== #10\nhead moved 9a9b665c -> dd62ac0e since the sha in our note\n" text
        assertNotContains "== #12\n" text
    , testCase "pr-watch-head-no-review-no-sha" $ do
        (report, _, calls) <- check headWorld headInput emptyState
        assertNotContains "== #9\n" $ watchText report
        [n | GotPull n <- calls] @?= map ForgeNumber [7, 8, 10, 11, 12]
        [() | GotTimeline (ForgeNumber 13) _ <- calls] @?= []
        length [() | AskedUser <- calls] @?= 1
    ]
  where
    a = fullSha "9a9b665c"
    b = fullSha "dd62ac0e"
    withHead h p = pull (fromIntegral p.number.unForgeNumber) "someone" Open (fullSha h) True
    headWorld =
        baseWorld
            { pulls =
                Map.fromList
                    [ (upstream, [pull n "someone" Open b True | n <- [7, 9, 10, 11, 12, 13]] <> [pull 8 "someone" Open a True])
                    ]
            , threads = threadsOf [thread n "someone" PullThread ThreadOpen late | n <- [7 .. 12]]
            , reviews =
                Map.fromList $
                    [ ((upstream, ForgeNumber n), [reviewBy 1 "me" Commented (Just a) (minutes (-(24 * 60)) (utc 1 0)), reviewBy 2 "me" ChangesRequested (Just a) (utc 1 0)])
                    | n <- [7, 8, 13]
                    ]
                        <> [((upstream, ForgeNumber 11), [reviewBy 3 "me" Approved (Just a) (utc 2 0), reviewBy 4 "me" ChangesRequested (Just b) (utc 1 0)])]
                        <> [((upstream, ForgeNumber n), [reviewBy 5 "other" Approved (Just a) (utc 1 0)]) | n <- [9, 10, 12]]
            }
    -- The window starts after every review, as the old test's did.
    headInput =
        baseInput
            { sinceOverride = Just $ utc 5 0
            , watchlist =
                parseWatchlist $
                    T.unlines
                        [ "7 CR 2026-12-07 (x)"
                        , "8 CR 2026-12-07 (x)"
                        , "11 approved 2026-12-07 (x)"
                        , "9 commented 2026-12-06 (x)"
                        , "10 approved 9a9b665c 2026-12-07 (x)"
                        , "12 approved (dd62ac0e) 2026-12-07"
                        , "13 CR 2026-12-07 (x)"
                        ]
            }


-- | The guards beyond the old scripts' tests.
scenarios :: TestTree
scenarios =
    testGroup
        "scenarios"
        [ testCase "a conflict is two false reads in a row; a true read resets it" $ do
            let world m = baseWorld {pulls = Map.fromList [(upstream, [pull 5 "me" Open (fullSha "aa") m])]}
            (r1, s1, _) <- check (world False) baseInput emptyState
            map (.mergeability) r1.merges @?= [Unknown]
            (r2, s2, _) <- check (world False) baseInput s1
            map (.mergeability) r2.merges @?= [Conflicting]
            (r3, s3, _) <- check (world True) baseInput s2
            r3.merges @?= []
            (r4, _, _) <- check (world False) baseInput s3
            map (.mergeability) r4.merges @?= [Unknown]
        , testCase "a read not worked out yet (GitHub's null) is no line and keeps the read before it" $ do
            let world m = baseWorld {pulls = Map.fromList [(upstream, [(pull 5 "me" Open (fullSha "aa") False) {mergeable = m}])]}
            (r1, s1, _) <- check (world HasConflicts) baseInput emptyState
            map (.mergeability) r1.merges @?= [Unknown]
            (r2, s2, _) <- check (world MergeNotComputed) baseInput s1
            r2.merges @?= []
            -- the conflicting read before it still counts (control: two in a row)
            (r3, _, _) <- check (world HasConflicts) baseInput s2
            map (.mergeability) r3.merges @?= [Conflicting]
        , testCase "an entry in two checks' windows is reported once; a new one still is" $ do
            let world extra =
                    baseWorld
                        { threads = threadsOf [thread 5 "me" PullThread ThreadOpen late]
                        , timelines = timelinesOf [(5, [entry 1 (Just "bob") (utc 10 5) $ CommentAdded "one"] <> extra)]
                        }
                overlapping = baseInput {sinceOverride = Just $ utc 10 0}
            (r1, s1, _) <- check (world []) overlapping emptyState
            length r1.threads @?= 1
            (r2, s2, _) <- check (world []) overlapping s1
            r2.threads @?= []
            (r3, _, _) <- check (world [entry 2 (Just "bob") (utc 10 6) $ CommentAdded "two"]) overlapping s2
            assertContains "bob: two" $ watchText r3
            assertNotContains "bob: one" $ watchText r3
        , testCase "our own comments and pushes are not news; others' are" $ do
            let world =
                    baseWorld
                        { threads = threadsOf [thread 5 "me" PullThread ThreadOpen late]
                        , timelines =
                            timelinesOf
                                [
                                    ( 5
                                    ,
                                        [ entry 1 (Just "me") (utc 10 1) $ CommentAdded "mine"
                                        , entry 2 (Just "me") (utc 10 2) $ HeadPushed $ Push False [fullSha "aa"]
                                        , entry 3 (Just "maint") (utc 10 3) $ HeadPushed $ Push True [fullSha "aa", fullSha "bb"]
                                        ]
                                    )
                                ]
                        }
            (report, _, _) <- check world baseInput emptyState
            let text = watchText report
            assertNotContains "mine" text
            assertNotContains "me: 1 commit" text
            assertContains "push 2026-12-08T10:03:00Z maint: 2 commit(s), forced" text
        , testCase "state changes name who made them, ours included" $ do
            let world =
                    baseWorld
                        { threads = threadsOf [thread 5 "me" PullThread ThreadClosed late, thread 6 "x" IssueThread ThreadOpen late]
                        , timelines =
                            timelinesOf
                                [ (5, [entry 1 (Just "maint") (utc 10 1) StateMerged])
                                , (6, [entry 2 (Just "me") (utc 10 2) StateClosed, entry 3 (Just "x") (utc 10 3) StateReopened])
                                ]
                        }
            (report, _, _) <- check world baseInput {extra = [ForgeNumber 6]} emptyState
            let text = watchText report
            assertContains "== #5\nstate merged 2026-12-08T10:01:00Z by maint" text
            assertContains "state closed 2026-12-08T10:02:00Z by me\nstate reopened 2026-12-08T10:03:00Z by x" text
        , testCase "others' new reviews, with their diff-line comments; old and our reviews are not" $ do
            let carol = (reviewBy 10 "carol" ChangesRequested (Just $ fullSha "aa") (utc 10 5)) {codeComments = 2}
                world =
                    baseWorld
                        { threads = threadsOf [thread 5 "me" PullThread ThreadOpen late]
                        , reviews =
                            Map.fromList
                                [
                                    ( (upstream, ForgeNumber 5)
                                    ,
                                        [ reviewBy 9 "carol" Approved (Just $ fullSha "aa") (utc 9 0)
                                        , carol
                                        , reviewBy 11 "me" Commented (Just $ fullSha "aa") (utc 10 6)
                                        , (reviewBy 12 "dave" PendingReview Nothing (utc 10 7)) {submittedAt = Nothing}
                                        ]
                                    )
                                ]
                        , reviewComments =
                            Map.fromList
                                [
                                    ( (upstream, ForgeNumber 5, ReviewId 10)
                                    ,
                                        [ lineComment 1 10 "carol" "src/a.rs" (OnNewLine 11) 0 "here" (utc 10 4)
                                        , lineComment 2 10 "carol" "src/a.rs" (OnOldLine 40) 1 "gone" (utc 10 4)
                                        ]
                                    )
                                ]
                        }
            (report, _, calls) <- check world baseInput {sinceOverride = Just $ utc 10 0} emptyState
            let text = watchText report
            assertContains "review 2026-12-08T10:05:00Z carol CHANGES_REQUESTED: review 10\nline 2026-12-08T10:04:00Z carol src/a.rs:11: here\nline 2026-12-08T10:04:00Z carol src/a.rs:40 (old): gone" text
            assertNotContains ": review 9\n" text
            assertNotContains ": review 11\n" text
            assertNotContains "dave" text
            [r | ListedReviewComments _ r <- calls] @?= [ReviewId 10]
        , testCase "a failed call fails the check" $ do
            let world = baseWorld {blockedBy = Just $ ServerError (apiPath ["user"]) 502}
                (result, _, _) = runPureEff $ runFake world $ program baseInput emptyState
            assertLeft result >>= (@?= WatchApi (ServerError (apiPath ["user"]) 502))
        ]


-- | Waits on the fake forge, check after check: which news ends a wait,
-- and the report that ends it holding the news that did not.
waking :: TestTree
waking =
    testGroup
        "waking"
        [ testCase "a stranger's comment on a watched pull request not ours does not end the wait; the report that does holds it" $ do
            let (result, _, checks) = waitOnFake WakeOurs watchedInput emptyState [quietWorld, quietWorld, closedElsewhere quietWorld]
            report <- assertRight result
            checks @?= 3
            newsOn 1783 report @?= [strangerComment, StateChanged WasClosed (utc 10 30) (Them $ Login "maint")]
        , testGroup "each kind of news the owner acts on ends the wait, with the stranger's comment" $
            [ endsTheWait name quietWorld (event quietWorld) found
            | (name, event, found) <- actedOn
            ]
                <> [ endsTheWait
                        "a conflict on ours (CONFLICTS with main)"
                        (conflicted quietWorld)
                        (conflicted quietWorld)
                        ((== Set.fromList [ForgeNumber 5]) . conflictSet)
                   ]
        , testGroup "others' reviews and pushes on a thread not ours wait for the report too" $
            [ testCase name $ do
                let (result, _, checks) = waitOnFake WakeOurs watchedInput emptyState [event quietWorld, closedElsewhere $ event quietWorld]
                report <- assertRight result
                checks @?= 2
                assertBool name $ any found $ newsOn 1783 report
            | (name, event, found) <-
                [ ("a review", reviewed 1783 "carol", \case NewReview {} -> True; _ -> False)
                , ("a push", pushed 1783 "someone", \case NewPush {} -> True; _ -> False)
                ]
            ]
        , testCase "--wake all ends the wait on the stranger's comment" $ do
            let (result, _, checks) = waitOnFake WakeAll watchedInput emptyState [quietWorld, closedElsewhere quietWorld]
            report <- assertRight result
            checks @?= 1
            newsOn 1783 report @?= [strangerComment]
        , testCase "a wait stopped after a quiet check leaves its news to the next check, once" $ do
            let (stopped, held, checks) = waitOnFake WakeOurs watchedInput emptyState [quietWorld]
            _ <- assertLeft stopped
            checks @?= 1
            (r1, s1, _) <- check quietWorld watchedInput {now = utc 13 0} held
            newsOn 1783 r1 @?= [strangerComment]
            (r2, _, _) <- check quietWorld watchedInput {now = utc 14 0} s1
            r2.threads @?= []
        , testCase "nothing is reported twice across two waits, even in overlapping windows" $ do
            let overlapping = watchedInput {sinceOverride = Just $ utc 9 0}
                second = onTimeline 1783 (entry 40 (Just "stranger") (utc 12 30) $ CommentAdded "again") $ closedElsewhere quietWorld
                bob = Activity (utc 13 0) (Login "bob") "on ours"
                (result1, kept1, _) = waitOnFake WakeOurs overlapping emptyState [quietWorld, closedElsewhere quietWorld]
                (result2, _, checks2) =
                    waitOnFake WakeOurs overlapping {now = utc 14 0} kept1 [second, onTimeline 5 (entry 41 (Just "bob") bob.at $ CommentAdded bob.body) second]
            report1 <- assertRight result1
            newsOn 1783 report1 @?= [strangerComment, StateChanged WasClosed (utc 10 30) (Them $ Login "maint")]
            report2 <- assertRight result2
            checks2 @?= 2
            newsOn 1783 report2 @?= [NewComment $ Activity (utc 12 30) (Login "stranger") "again"]
            newsOn 5 report2 @?= [NewComment bob]
        ]
  where
    endsTheWait name before after found = testCase name $ do
        let (result, _, checks) = waitOnFake WakeOurs watchedInput emptyState [before, after]
        report <- assertRight result
        checks @?= 2
        assertBool "the stranger's comment is in the report" $ strangerComment `elem` newsOn 1783 report
        assertBool name $ found report
    actedOn :: [(String, World -> World, WatchReport -> Bool)]
    actedOn =
        [ ("a review on ours from someone else", reviewed 5 "carol", any isReview . newsOn 5)
        , ("a comment on ours from someone else", onTimeline 5 $ entry 21 (Just "bob") (utc 10 21) $ CommentAdded "on ours", any isComment . newsOn 5)
        , ("a push to ours by someone else", pushed 5 "maint", any isPush . newsOn 5)
        , ("ours closed", changed 5 22 StateClosed, elem (StateChanged WasClosed (utc 10 22) (Them $ Login "maint")) . newsOn 5)
        , ("ours merged", changed 5 23 StateMerged, elem (StateChanged WasMerged (utc 10 23) (Them $ Login "maint")) . newsOn 5)
        , ("ours reopened", changed 5 24 StateReopened, elem (StateChanged WasReopened (utc 10 24) (Them $ Login "maint")) . newsOn 5)
        , ("a watched thread not ours closed", closedElsewhere, elem (StateChanged WasClosed (utc 10 30) (Them $ Login "maint")) . newsOn 1783)
        , ("a watched thread not ours merged", changed 1783 25 StateMerged, elem (StateChanged WasMerged (utc 10 25) (Them $ Login "maint")) . newsOn 1783)
        , ("a watched thread not ours reopened", changed 1783 26 StateReopened, elem (StateChanged WasReopened (utc 10 26) (Them $ Login "maint")) . newsOn 1783)
        , ("a watched thread not ours whose head moved past our review", headAt 1783 movedHead, any isHeadMoved . newsOn 1783)
        ]
    isReview = \case NewReview {} -> True; _ -> False
    isComment = \case NewComment a -> a.author == Login "bob"; _ -> False
    isPush = \case NewPush {} -> True; _ -> False
    isHeadMoved = \case HeadMoved {} -> True; _ -> False
    changed n i event = onTimeline n $ entry i (Just "maint") (minutes (fromIntegral i - 12) (utc 10 12)) event
    reviewed n who w = w {reviews = Map.insertWith (flip (<>)) (upstream, ForgeNumber n) [reviewBy 30 who Commented (Just reviewedHead) (utc 10 20)] w.reviews}
    pushed n who = onTimeline n $ entry 31 (Just who) (utc 10 20) $ HeadPushed $ Push False [movedHead]
    conflicted w = w {pulls = Map.adjust (map $ \p -> if p.number == ForgeNumber 5 then p {mergeable = HasConflicts} else p) upstream w.pulls}
    headAt n h w = w {pulls = Map.adjust (map $ \p -> if p.number == ForgeNumber n then pull n "someone" Open h True else p) upstream w.pulls}


-- | Our own acts never end a wait; @--wake decisions@ waits for a change
-- in our pull requests' readiness, a close, merge or reopen of one by
-- someone else, or a conflict.
deciding :: TestTree
deciding =
    testGroup
        "deciding"
        [ testGroup "our own push, close, merge or reopen never ends a wait, at any level" $
            [ testCase (T.unpack (renderWake wake) <> ": " <> name) $ do
                let (result, _, checks) = waitOnFake wake input emptyState [act calm, closedElsewhere $ act calm]
                report <- assertRight result
                checks @?= 2
                assertBool "reported as it was before" $ reported $ newsOn 5 report
            | wake <- [minBound .. maxBound]
            , (name, act, reported) <- ownActs
            ]
        , testGroup "decisions: on ours only readiness, someone else's close, merge or reopen, or a conflict ends the wait" $
            [ testCase name $ do
                let (result, _, checks) = waitOnFake WakeDecisions input emptyState script
                report <- assertRight result
                checks @?= expected
                assertBool "the news is in the report" $ found report
            | (name, script, expected, found) <-
                [ ("a review on ours whose author does not count (decision unchanged) waits", waitsFor $ reviewed 5 "carol", 3, any isReview . newsOn 5)
                , ("a comment on ours from someone else waits", waitsFor $ by "bob" 5 21 $ CommentAdded "on ours", 3, any isComment . newsOn 5)
                , ("a push to ours by someone else waits", waitsFor $ by "maint" 5 21 $ HeadPushed $ Push False [movedHead], 3, any isPush . newsOn 5)
                ,
                    ( "a review that flips the decision ends it"
                    , [calm, reviewed 5 "carol" $ readyAs (Just ReviewApproved) (Just StatusBlocked) calm]
                    , 2
                    , \r -> any isReview (newsOn 5 r) && r.readiness == Just [fiveIs $ DecisionChanged (Just ReviewRequired) (Just ReviewApproved)]
                    )
                ,
                    ( "the merge state going from BLOCKED to CLEAN ends it"
                    , [calm, readyAs (Just ReviewRequired) (Just StatusClean) calm]
                    , 2
                    , (== Just [fiveIs $ StatusChanged StatusBlocked StatusClean]) . (.readiness)
                    )
                , ("ours closed by someone else ends it", [calm, by "maint" 5 22 StateClosed calm], 2, elem (StateChanged WasClosed (utc 10 22) (Them $ Login "maint")) . newsOn 5)
                , ("ours merged by someone else ends it", [calm, by "maint" 5 23 StateMerged calm], 2, elem (StateChanged WasMerged (utc 10 23) (Them $ Login "maint")) . newsOn 5)
                , ("ours reopened by someone else ends it", [calm, by "maint" 5 24 StateReopened calm], 2, elem (StateChanged WasReopened (utc 10 24) (Them $ Login "maint")) . newsOn 5)
                , ("a conflict on ours ends it", [conflicted calm, conflicted calm], 2, (== Set.fromList [ForgeNumber 5]) . conflictSet)
                , ("a watched thread not ours whose head moved ends it, as with ours", [calm, headAt 1783 movedHead calm], 2, any isHeadMoved . newsOn 1783)
                ]
            ]
        , testCase "--wake ours keeps today's behaviour: a comment on ours ends it, a readiness change alone does not" $ do
            let (commented, _, checks1) = waitOnFake WakeOurs input emptyState [calm, by "bob" 5 21 (CommentAdded "on ours") calm]
                approved = readyAs (Just ReviewApproved) (Just StatusBlocked) calm
                (readied, _, checks2) = waitOnFake WakeOurs input emptyState [calm, approved, closedElsewhere approved]
            _ <- assertRight commented
            checks1 @?= 2
            report <- assertRight readied
            checks2 @?= 3
            report.readiness @?= Just [fiveIs $ DecisionChanged (Just ReviewRequired) (Just ReviewApproved)]
        , testCase "--wake all ends the wait on a readiness change alone" $ do
            let (result, _, checks) = waitOnFake WakeAll input emptyState [calm, readyAs (Just ReviewRequired) (Just StatusClean) calm]
            _ <- assertRight result
            checks @?= 2
        , testCase "on Forgejo, which cannot tell readiness, decisions waits as ours" $ do
            let forgejo = calm {forge = Forgejo}
                (result, _, checks) = waitOnFake WakeDecisions input emptyState [forgejo, by "bob" 5 21 (CommentAdded "on ours") forgejo]
            report <- assertRight result
            checks @?= 2
            report.readiness @?= Nothing
        , testCase "a first read never ends a wait, and is remembered" $ do
            let (stopped, kept, checks) = waitOnFake WakeDecisions input emptyState [calm]
            _ <- assertLeft stopped
            checks @?= 1
            kept.lastReadiness @?= Map.fromList [(ForgeNumber 5, Readiness (Just ReviewRequired) (Just StatusBlocked))]
        , testCase "readiness is asked once per check, for our open pull requests" $ do
            (_, _, calls) <- check calm input emptyState
            [ns | GotReadiness ns <- calls] @?= [[ForgeNumber 5]]
        , testCase "a merge state GitHub has not worked out is no line and keeps the last one" $ do
            let open = [pull 5 "me" Open (fullSha "aa") True]
                clean = Map.fromList [(ForgeNumber 5, Readiness (Just ReviewApproved) (Just StatusClean))]
                unknown = Map.fromList [(ForgeNumber 5, Readiness (Just ReviewApproved) Nothing)]
                blocked = Map.fromList [(ForgeNumber 5, Readiness (Just ReviewApproved) (Just StatusBlocked))]
                (lines1, kept) = readinessLines clean open (Just unknown)
            lines1 @?= Just []
            kept @?= clean
            fst (readinessLines kept open (Just blocked)) @?= Just [ReadinessLine (ForgeNumber 5) "Pull request 5" $ StatusChanged StatusClean StatusBlocked]
            readinessLines clean open Nothing @?= (Nothing, Map.empty)
        ]
  where
    -- Every check looks back to 9:30, as the news here is older than the
    -- checks; what was reported is not reported again.
    input = watchedInput {sinceOverride = Just $ utc 9 30}
    -- 5 is ours, review required and blocked; 1783 is watched; nothing
    -- else has happened.
    calm = readyAs (Just ReviewRequired) (Just StatusBlocked) $ onGitHub quietWorld {timelines = Map.empty}
    readyAs d st w = w {pullReadiness = Map.fromList [((upstream, ForgeNumber 5), Readiness d st)]}
    fiveIs = ReadinessLine (ForgeNumber 5) "Pull request 5"
    waitsFor event = [calm, event calm, closedElsewhere $ event calm]
    -- An act of ours on 5, and whether the report shows it.
    ownActs :: [(String, World -> World, [WatchItem] -> Bool)]
    ownActs =
        [ ("ours closed by the owner", by "me" 5 22 StateClosed, elem (StateChanged WasClosed (utc 10 22) (Us $ Login "me")))
        , ("ours merged by the owner", by "me" 5 23 StateMerged, elem (StateChanged WasMerged (utc 10 23) (Us $ Login "me")))
        , ("ours reopened by the owner", by "me" 5 24 StateReopened, elem (StateChanged WasReopened (utc 10 24) (Us $ Login "me")))
        , ("a push by the signed-in owner, not news as before", by "me" 5 21 $ HeadPushed $ Push False [movedHead], not . any isPush)
        , ("a push by the owner, signed in as a helper", signedInAs "helper" . by "me" 5 21 (HeadPushed $ Push False [movedHead]), any isPush)
        , ("ours closed by the signed-in helper", signedInAs "helper" . by "helper" 5 22 StateClosed, elem (StateChanged WasClosed (utc 10 22) (Us $ Login "helper")))
        ]
    -- Signed in as someone else, so the owner's review on 1783 is gone.
    signedInAs who w = w {user = Right $ Login who, reviews = Map.empty}
    by who n i event = onTimeline n $ entry i (Just who) (minutes (fromIntegral i - 12) (utc 10 12)) event
    reviewed n who w = w {reviews = Map.insertWith (flip (<>)) (upstream, ForgeNumber n) [reviewBy 30 who Commented (Just reviewedHead) (utc 10 20)] w.reviews}
    conflicted w = w {pulls = Map.adjust (map $ \p -> if p.number == ForgeNumber 5 then p {mergeable = HasConflicts} else p) upstream w.pulls}
    headAt n h w = w {pulls = Map.adjust (map $ \p -> if p.number == ForgeNumber n then pull n "someone" Open h True else p) upstream w.pulls}
    isReview = \case NewReview {} -> True; _ -> False
    isComment = \case NewComment a -> a.author == Login "bob"; _ -> False
    isPush = \case NewPush {} -> True; _ -> False
    isHeadMoved = \case HeadMoved {} -> True; _ -> False


-- | A stranger's comment on 1783, a watched pull request not ours.
strangerComment :: WatchItem
strangerComment = NewComment $ Activity (utc 10 1) (Login "stranger") "drive-by"


-- | 5 is ours; 1783, someone's, is on the watchlist, with our change
-- request at its head and the stranger's comment.
quietWorld :: World
quietWorld =
    baseWorld
        { pulls = Map.fromList [(upstream, [pull 5 "me" Open (fullSha "aa") True, pull 1783 "someone" Open reviewedHead True])]
        , threads = threadsOf [thread 5 "me" PullThread ThreadOpen late, thread 1783 "someone" PullThread ThreadOpen late]
        , timelines = timelinesOf [(1783, [entry 1 (Just "stranger") (utc 10 1) $ CommentAdded "drive-by"])]
        , reviews = Map.fromList [((upstream, ForgeNumber 1783), [reviewBy 2 "me" ChangesRequested (Just reviewedHead) (utc 9 0)])]
        }


-- | 1783 closed by a maintainer: news that ends a wait.
closedElsewhere :: World -> World
closedElsewhere = onTimeline 1783 $ entry 20 (Just "maint") (utc 10 30) StateClosed


-- | An entry added to a thread's timeline.
onTimeline :: Natural -> TimelineEntry -> World -> World
onTimeline n e w = w {timelines = Map.insertWith (flip (<>)) (upstream, ForgeNumber n) [e] w.timelines}


-- | Where 1783's head was when we asked for changes, and where it moves.
reviewedHead, movedHead :: Sha
reviewedHead = fullSha "9a9b665c"
movedHead = fullSha "dd62ac0e"


watchedInput :: WatchInput
watchedInput = baseInput {watchlist = parseWatchlist "1783 CR 2026-12-07\n"}


-- | A thread's news in a report.
newsOn :: Natural -> WatchReport -> [WatchItem]
newsOn n report = concat [toList t.items | t <- report.threads, t.number == ForgeNumber n]


-- | One check through the real interpreters on the local server, serving
-- the fixtures; the fake, holding the same fixtures, gives the same
-- report and state.
throughTheServer :: TestTree
throughTheServer =
    testCase "watchOnce through the real interpreters matches the fake on the fixtures" $ do
        pullRaw <- fixtureFile "pull-branch.json"
        threadsRaw <- fixtureFile "issues-updated.json"
        timelineRaw <- fixtureFile "timeline.json"
        reviewsRaw <- fixtureFile "reviews.json"
        commentsRaw <- fixtureFile "review-comments.json"
        open <- decoded decodePull pullRaw
        threads <- decoded (arrayOf decodeThread) threadsRaw
        timeline <- decoded (arrayOf decodeTimelineEntry) timelineRaw
        reviews <- decoded (arrayOf decodeReview) reviewsRaw
        comments <- decoded (arrayOf decodeReviewComment) commentsRaw
        let me = Login "author-a"
            input =
                WatchInput
                    { repo = upstream
                    , owner = me
                    , watchlist = []
                    , extra = [ForgeNumber 14]
                    , now = utc 12 0
                    , sinceOverride = Just $ utc 0 0
                    }
            world =
                emptyWorld
                    { user = Right me
                    , pulls = Map.fromList [(upstream, [open])]
                    , threads = Map.fromList [(upstream, threads)]
                    , timelines = Map.fromList [((upstream, ForgeNumber 12), timeline)]
                    , reviews = Map.fromList [((upstream, ForgeNumber 12), reviews)]
                    , reviewComments = Map.fromList [((upstream, ForgeNumber 12, ReviewId 6495), comments)]
                    }
            listing = jsonReply status200 [("x-total-count", "1")]
            counted n = jsonReply status200 [("x-total-count", n)]
            handler r = pure $ case drop 2 r.path of
                ["user"] -> jsonReply status200 [] "{\"login\":\"author-a\"}"
                ["repos", "upstream", "game", "pulls"]
                    | "poster=author-a" `BS.isInfixOf` r.query -> listing $ "[" <> pullRaw <> "]"
                ["repos", "upstream", "game", "issues"] -> counted "3" threadsRaw
                ["repos", "upstream", "game", "issues", "12", "timeline"] -> counted "9" timelineRaw
                ["repos", "upstream", "game", "issues", _, "timeline"] -> counted "0" "null"
                ["repos", "upstream", "game", "pulls", "12", "reviews"] -> counted "5" reviewsRaw
                ["repos", "upstream", "game", "pulls", "12", "reviews", "6495", "comments"] -> counted "2" commentsRaw
                _ -> jsonReply status404 [] "{\"message\":\"not found\"}"
        real <- withFixture handler $ \port seen -> do
            client <- testClient port (Just testToken)
            (result, _) <-
                runEff $
                    runLogCollect $
                        runServerHttp client $
                            runPullsHttp client $
                                runIssuesHttp client $
                                    runTimelineHttp client $
                                        runReviewsHttp client $
                                            watchOnce input emptyState
            requests <- seen
            mapM_ (\req -> assertNotContains "404" $ T.pack $ show req.path) requests
            pure result
        let (fake, _, _) = runPureEff $ runFake world $ program input emptyState
        real @?= fake
        checked <- assertRight real
        let report = checked.report
            text = watchText report
        assertPlainAscii text
        -- 12 is ours and updated; 13 is someone else's; 14 is named.
        map (.number) report.threads @?= [ForgeNumber 12]
        assertContains "comment 2026-12-09T22:01:51Z reviewer-c: Did you try the other path?" text
        assertContains "review 2026-12-09T17:49:49Z reviewer-b COMMENTED: " text
        assertContains "push 2026-12-09T22:38:45Z person-e: 2 commit(s)" text
        assertContains "state merged 2026-12-09T23:06:55Z by maintainer-d" text
        -- The review's diff-line comments are ours, so not news.
        assertNotContains "line " text


-- | Run a check on the fake forge.
check :: World -> WatchInput -> WatchState -> IO (WatchReport, WatchState, [FakeCall])
check world input state = do
    let (result, _, calls) = runPureEff $ runFake world $ program input state
    checked <- assertRight result
    assertPlainAscii $ watchText checked.report
    pure (checked.report, checked.printed, calls)


program
    :: WatchInput
    -> WatchState
    -> Eff '[State World, State [FakeCall]] (Either WatchError Checked)
program input state =
    runServerFake $
        runPullsFake $
            runIssuesFake $
                runTimelineFake $
                    runReviewsFake $
                        watchOnce input state


-- | A wait on the fake forge, wired as the runner wires it: each check
-- runs on the next world of the script, from the state the check before
-- kept, the n-th check (from 0) n minutes after the input's now. The
-- result, the state kept last, and the checks made; a script that runs out
-- fails the wait.
waitOnFake :: Wake -> WatchInput -> WatchState -> [World] -> (Either WatchError WatchReport, WatchState, Int)
waitOnFake wake input start worlds = (result, kept, made)
  where
    (result, (_, kept, made)) = S.runState (waitForNews wake waiting next) (worlds, start, 0)
    waiting =
        Waiting
            { keep = \state -> Right () <$ S.modify (\(ws, _, n) -> (ws, state, n))
            , pause = pure ()
            , transient = const False
            , beforeRetry = \_ _ -> pure ()
            }
    next = S.state $ \(ws, state, n) -> case ws of
        w : more ->
            let (r, _, _) = runPureEff $ runFake w $ program input {now = minutes n input.now} state
             in (r, (more, state, n + 1))
        [] -> (Left $ WatchStateUnreadable "the script ran out", ([], state, n))


-- | A report as a check with no state to keep.
unkept :: WatchReport -> Checked
unkept report = Checked {report, printed = emptyState, held = emptyState}


-- | 'waitForNews' over scripted checks: the result, the checks made and
-- the pauses taken.
scripted :: [WatchReport] -> (Either () WatchReport, Int, Int)
scripted reports =
    let waiting = Waiting {keep = const $ pure $ Right (), pause, transient = const False, beforeRetry = \_ _ -> pure ()}
        (result, (rest, pauses)) = S.runState (waitForNews WakeOurs waiting next) (reports, 0 :: Int)
     in (result, length reports - length rest, pauses)
  where
    pause = S.modify $ \(rs, p) -> (rs, p + 1)
    next =
        S.state $ \(rs, p) -> case rs of
            r : more -> (Right $ unkept r, (more, p))
            [] -> (Left (), ([], p))


-- | 'waitForNews' over scripted checks that may fail, retrying what
-- 'transientWatchError' allows: the result, each retry announced (its
-- number in a row and the failure), and the pauses between quiet checks.
retried :: [Either WatchError WatchReport] -> (Either WatchError WatchReport, [(Int, WatchError)], Int)
retried script = (result, reverse said, pauses)
  where
    (result, (_, said, pauses)) = S.runState (waitForNews WakeOurs waiting next) (script, [], 0 :: Int)
    waiting =
        Waiting
            { keep = const $ pure $ Right ()
            , pause = S.modify $ \(s, r, p) -> (s, r, p + 1)
            , transient = transientWatchError
            , beforeRetry = \n e -> S.modify $ \(s, r, p) -> (s, (n, e) : r, p)
            }
    next = S.state $ \(s, r, p) -> case s of
        c : more -> (unkept <$> c, (more, r, p))
        [] -> (Left $ WatchStateUnreadable "the script ran out", ([], r, p))


-- | A world where we are @me@, with one open pull request of ours, 5, not
-- updated.
baseWorld :: World
baseWorld = emptyWorld {user = Right $ Login "me", pulls = Map.fromList [(upstream, [pull 5 "me" Open (fullSha "aa") True])]}


baseInput :: WatchInput
baseInput =
    WatchInput
        { repo = upstream
        , owner = Login "me"
        , watchlist = []
        , extra = []
        , now = utc 12 0
        , sinceOverride = Nothing
        }


-- | After every time the tests use for events.
late :: UTCTime
late = utc 23 0


threadsOf :: [Thread] -> Map.Map RepoRef [Thread]
threadsOf ts = Map.fromList [(upstream, ts)]


timelinesOf :: [(Natural, [TimelineEntry])] -> Map.Map (RepoRef, ForgeNumber) [TimelineEntry]
timelinesOf entries = Map.fromList [((upstream, ForgeNumber n), es) | (n, es) <- entries]


reportWith :: [WatchItem] -> WatchReport
reportWith items =
    WatchReport
        { since = utc 1 0
        , watched = [ForgeNumber 1]
        , threads = [ThreadNews (ForgeNumber 1) Ours ne | Just ne <- [NE.nonEmpty items]]
        , merges = []
        , readiness = Nothing
        }


branch :: Text -> BranchName
branch = BranchName


decoded :: (Value -> Parser a) -> LBS.ByteString -> IO a
decoded decode raw = do
    value <- assertRight $ eitherDecode raw
    assertRight $ parseEither decode value


-- | Every non-null entry of an array, as a listing reads it.
arrayOf :: (Value -> Parser a) -> Value -> Parser [a]
arrayOf decode = Aeson.withArray "array" $ traverse decode . filter (/= Aeson.Null) . toList


-- | A fresh directory under the system's temporary directory, removed
-- after.
withTempDir :: (FilePath -> IO a) -> IO a
withTempDir = withSystemTempDirectory "larp-tools-test"


-- | The report as text.
watchText :: WatchReport -> Text
watchText = plainText . renderWatch
