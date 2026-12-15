{- | @review post@. The decisions (pull request checks, the plan, newer
activity, read-back comparison, exit codes, the privacy scan, the
comments file) are tested without fakes; the old @post-review.sh@ tests
are ported by name as scenarios on the fake forge, with the new guards
beside them; and one post runs through the real interpreters on the
local server, which checks what was sent.
-}
module LarpTools.Review.PostTest
    ( tests
    ) where

import Control.Concurrent.STM (atomically, modifyTVar', newTVarIO, readTVarIO, writeTVar)
import Data.Aeson (Value, object, (.=))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Effectful (Eff, runEff, runPureEff)
import Effectful.State.Static.Local (State)
import Network.HTTP.Types (status200, status404, status503)
import Network.Wai (Response, responseLBS)
import Numeric.Natural (Natural)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Assert (assertContains, assertLeft, assertNotContains, assertPrintsAscii, assertRight)
import LarpTools.Body (normalizeBody)
import LarpTools.Build (fullSha, issueComment, lineComment, minutes, pull, reviewBy, upstream, utc)
import LarpTools.Fake
    ( FakeCall (..)
    , World (..)
    , WriteQuirk (..)
    , emptyWorld
    , runFake
    , runIssuesFake
    , runLogCollect
    , runPullsFake
    , runReviewWritesFake
    , runReviewsFake
    , runServerFake
    )
import LarpTools.Fixture (Recorded (..), fixtureFile, jsonReply, testClient, testToken, withFixture)
import LarpTools.Forge.Effect.Issues (runIssuesHttp)
import LarpTools.Forge.Effect.Pulls (runPullsHttp)
import LarpTools.Forge.Effect.ReviewWrites (runReviewWritesHttp)
import LarpTools.Forge.Effect.Reviews (runReviewsHttp)
import LarpTools.Forge.Effect.Server (runServerHttp)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Pull (PrState (..), PullRequest (locked))
import LarpTools.Forge.Review
    ( NewReview (..)
    , PostedLine (..)
    , Review (..)
    , ReviewComment (..)
    , ReviewEvent (..)
    , ReviewId (..)
    , ReviewState (..)
    )
import LarpTools.Forge.Types (ForgeNumber (..), Login (..), Sha, ShaPrefix, apiPath, mkShaPrefix, renderSha)
import LarpTools.Review.Activity (floorSeconds)
import LarpTools.Review.Comments (DraftComment (..), parseComments)
import LarpTools.Review.Diff (CommentTarget (..), NotInDiff (..), Side (..))
import LarpTools.Review.Post (ActivityItem (..), Mismatch (..), Plan (..), PostInput (..), PostOutcome (..), PostReviewError (..), Stage (..), activityItems, compareReadBack, compareSubmitted, describePostReviewError, newerActivity, postExitCode, postReview, renderOutcome)
import LarpTools.Review.Privacy (Term, describeHit, mkTerm, scan, withoutTerm)


tests :: TestTree
tests =
    testGroup
        "Review.Post"
        [ decisions
        , privacy
        , commentsFile
        , ported
        , guards
        , throughTheServer
        ]


decisions :: TestTree
decisions =
    testGroup
        "pure"
        [ testCase "newer activity: others' items at or after the body file, unless --seen-after covers them" $ do
            let items =
                    [ ActivityItem (Login "bob") (utc 10 5) "first" "u1"
                    , ActivityItem (Login "erin") (utc 10 2) "second" "u2"
                    , ActivityItem (Login "me") (utc 10 30) "ours" "u3"
                    , ActivityItem (Login "old") (utc 9 59) "older" "u4"
                    ]
            err <- assertLeft $ newerActivity (Login "me") (utc 10 0) Nothing items
            case err of
                NewerActivity new -> map (.author) (NE.toList new) @?= [Login "bob", Login "erin"]
                other -> assertFailure $ "expected NewerActivity, got " <> show other
            _ <- assertLeft $ newerActivity (Login "me") (utc 10 0) (Just $ minutes (-1) (utc 10 5)) items
            _ <- assertRight $ newerActivity (Login "me") (utc 10 0) (Just $ utc 10 5) items
            _ <- assertRight $ newerActivity (Login "me") (utc 10 0) Nothing [ActivityItem (Login "me") (utc 11 0) "x" "u"]
            assertRight $ newerActivity (Login "me") (utc 10 0) Nothing [ActivityItem (Login "x") (minutes (-1) (utc 10 0)) "x" "u"]
        , testCase "pending reviews and review requests are not activity, even with a time" $ do
            let pending = (reviewBy 1 "bob" PendingReview Nothing (utc 10 5)) {stale = False}
                request = (reviewBy 2 "carol" ReviewRequested Nothing (utc 10 6)) {stale = False}
                submitted = reviewBy 3 "dave" Commented (Just headSha) (utc 10 7)
            map (.author) (activityItems [] [pending, request, submitted] []) @?= [Login "dave"]
        , testCase "a body file's time counts in whole seconds, as the forge's do" $ do
            floorSeconds (UTCTime (fromGregorian 2026 12 10) 61.9) @?= UTCTime (fromGregorian 2026 12 10) 61
            floorSeconds (UTCTime (fromGregorian 2026 12 10) 61) @?= UTCTime (fromGregorian 2026 12 10) 61
        , testCase "a round trip's carriage returns, trailing spaces and end blank lines do not count" $ do
            normalizeBody "Looks fine.\r\n\r\nOne nit.  \r\n\r\n" @?= "Looks fine.\n\nOne nit."
            normalizeBody "a\rb" @?= "ab"
            (normalizeBody "a\nb" == normalizeBody "a\nc") @?= False
        , testCase "read-back: as planned passes; each difference is named" $ do
            plan <- okPlan
            let pending =
                    (reviewBy 99 "me" PendingReview (Just headSha) (utc 11 0))
                        { body = "Looks fine.\r\n\r\nOne nit.\r\n"
                        , submittedAt = Nothing
                        }
                posted =
                    [ postedComment 1 "src/a.rs" (OnNewLine 11) 0 "Try:\r\n\r\n```suggestion\r\nadded eleven\r\n```"
                    , postedComment 2 "src/a.rs" (OnNewLine 12) 1 "two lines"
                    , postedComment 3 "src/a.rs" (OnOldLine 40) 0 "old line"
                    ]
            compareReadBack plan pending (reverse posted) @?= []
            compareReadBack plan pending {body = "older", stale = False} posted @?= [BodyDiffers "older"]
            compareReadBack plan pending {state = Commented, stale = False} posted @?= [StateDiffers Commented]
            compareReadBack plan pending {commit = Nothing, stale = False} posted @?= [CommitDiffers Nothing]
            compareReadBack plan pending (take 2 posted <> [postedComment 3 "src/a.rs" (OnOldLine 41) 0 "old line"])
                @?= [CommentMissing "comment 3 (src/a.rs:40 LEFT)"]
            compareReadBack plan pending (take 2 posted) @?= [CommentMissing "comment 3 (src/a.rs:40 LEFT)", CommentCount 3 2]
            compareSubmitted plan pending {state = Approved, stale = False} @?= []
            compareSubmitted plan pending {state = Commented, stale = False} @?= [StateDiffers Commented]
        , testCase "exit codes match post-review.sh's" $ do
            let hit = case scan [term "secret"] "a secret" [] of
                    h : _ -> h
                    [] -> error "no hit"
                rid = ReviewId 1
                failure = NotFound $ apiPath []
            map
                postExitCode
                [ PrivacyHits $ hit :| []
                , PrUnreadable failure
                , PrNotOpen Closed
                , PrLocked
                , HeadMoved prefix headSha
                , CannotJudgeOwnPull Approve
                , DiffUnreadable failure
                , NotInDiff $ (draft 1 "x" 1, OutsideHunk) :| []
                , PendingReviewExists rid
                , ActivityUnreadable failure
                , NewerActivity $ ActivityItem (Login "x") (utc 1 0) "t" "u" :| []
                , ChangedBeforeWrite Nothing headSha Open headSha
                , PostFailed failure
                , ReadBackUnreadable rid WhilePending failure
                , ReadBackMismatch rid AfterSubmit []
                , SubmitFailed rid failure
                ]
                @?= [4, 3, 3, 3, 3, 2, 6, 6, 3, 7, 7, 3, 5, 5, 5, 5]
        ]


privacy :: TestTree
privacy =
    testGroup
        "privacy"
        [ testCase "terms match any case, on body and comment lines, named by place" $ do
            let hits = scan [term "Secret/", term "codename"] "fine line\nsee ~/secret/thing here\n" [draft 2 "src/a.rs" 1 `withBody` "ok\nas in CODENAME here"]
            map describeHit hits @?= ["body line 2: see ~/secret/thing here", "comment 2 line 2: as in CODENAME here"]
        , testCase "a term ending in \\b needs no letter, digit or underscore after it" $ do
            length (scan [term ".dat\\b"] "a file.dat, and" []) @?= 1
            length (scan [term ".dat\\b"] "a file.dat" []) @?= 1
            length (scan [term ".dat\\b"] "a file.data and a file.dat_x" []) @?= 0
            length (scan [term ".dat"] "a file.data" []) @?= 1
        , testCase "--allow drops one configured term; an unknown one is refused" $ do
            let terms = [term "a.log", term "codename"]
            kept <- assertRight $ withoutTerm "a.log" terms
            map show kept @?= [show $ term "codename"]
            _ <- assertLeft $ withoutTerm "a\\.log" terms
            pure ()
        , testCase "an empty term, or \\b inside one, is refused" $ do
            _ <- assertLeft $ mkTerm ""
            _ <- assertLeft $ mkTerm "\\b"
            _ <- assertLeft $ mkTerm "a\\bc"
            _ <- assertRight $ mkTerm "abc\\b"
            pure ()
        ]


commentsFile :: TestTree
commentsFile =
    testGroup
        "comments file"
        [ testCase "the old good file parses, ranges included" $ do
            drafts <- assertRight $ parseComments cOk
            map (.index) (NE.toList drafts) @?= [1, 2, 3]
        , testCase "post-review-comments-bad-file (the file's part)" $
            mapM_
                (assertLeft . parseComments)
                [ "not json"
                , "{}"
                , "[]"
                , "[{\"path\":\"a\",\"line\":1,\"side\":\"RIGHT\"}]"
                , "[{\"path\":\"a\",\"line\":\"1\",\"side\":\"RIGHT\",\"body\":\"x\"}]"
                , "[{\"path\":\"a\",\"line\":1,\"side\":\"UP\",\"body\":\"x\"}]"
                , "[{\"path\":\"a\",\"line\":3,\"start_line\":5,\"side\":\"RIGHT\",\"body\":\"x\"}]"
                , "[{\"path\":\"a\",\"line\":3,\"side\":\"RIGHT\",\"body\":\"x\",\"extra\":1}]"
                , "[{\"path\":\"a\",\"line\":true,\"side\":\"RIGHT\",\"body\":\"x\"}]"
                ]
        , testCase "a range across sides is refused: Forgejo comments on one side" $ do
            err <- assertLeft $ parseComments "[{\"path\":\"a\",\"line\":3,\"start_line\":2,\"start_side\":\"LEFT\",\"side\":\"RIGHT\",\"body\":\"x\"}]"
            assertContains "one side" err
        ]


-- | The old bash tests, by name, on the fake forge.
ported :: TestTree
ported =
    testGroup
        "ported"
        [ testCase "post-review-ok" $ do
            (result, _, calls) <- post okWorld bodyOnly
            outcome <- assertRight result
            renderOutcome Forgejo outcome @?= "COMMENTED https://forge.test/review/100\n"
            [new.commit | CreatedReview _ new <- calls] @?= [headSha]
            [e | SubmittedReview _ _ e <- calls] @?= [Comment]
        , testCase "post-review-head-moved" $ do
            (result, _, calls) <- post okWorld bodyOnly {expectedHead = shaPrefix "1234567"}
            err <- assertLeft result
            postExitCode err @?= 3
            writes calls @?= 0
        , testCase "post-review-closed" $ do
            let closed = okWorld {pulls = Map.fromList [(upstream, [pull 7 "author-b" Merged headSha True])]}
            (result, _, calls) <- post closed bodyOnly
            assertLeft result >>= (@?= PrNotOpen Merged)
            writes calls @?= 0
        , testCase "post-review-privacy" $ do
            (result, _, calls) <- post okWorld bodyOnly {body = "fine line\nsee ~/Private/thing here\n", dryRun = False}
            err <- assertLeft result
            postExitCode err @?= 4
            assertContains "Private/thing" $ describePostReviewError err
            calls @?= []
        , testCase "post-review-readback-mismatch" $ do
            (result, _, _) <- post okWorld {quirks = [StoreBodyAs "some older body\r\n"]} bodyOnly
            err <- assertLeft result
            postExitCode err @?= 5
            let text = describePostReviewError err
            assertContains "some older body" text
            assertContains "is pending" text
        , testCase "post-review-comments-ok" $ do
            input <- withComments bodyOnly {event = Approve, dryRun = False}
            (result, world, calls) <- post okWorld input
            outcome <- assertRight result
            renderOutcome Forgejo outcome @?= "APPROVED https://forge.test/review/100\n"
            [() | GotDiff _ <- calls] @?= [()]
            [length new.comments | CreatedReview _ new <- calls] @?= [3]
            -- What the forge holds afterwards: the three comments where planned.
            map (.line) (Map.findWithDefault [] (upstream, ForgeNumber 7, ReviewId 100) world.reviewComments)
                @?= [OnNewLine 11, OnNewLine 12, OnOldLine 40]
            [r.state | r <- Map.findWithDefault [] (upstream, ForgeNumber 7) world.reviews, r.reviewId == ReviewId 100] @?= [Approved]
        , testCase "post-review-comment-not-in-diff" $
            -- outside a hunk, a file with no patch, a file not in the PR, a range across hunks
            mapM_
                ( \(extra, why) -> do
                    drafts <- assertRight $ parseComments $ "[{\"path\":\"src/a.rs\",\"line\":11,\"side\":\"RIGHT\",\"body\":\"fine\"}, " <> extra <> "]"
                    (result, _, calls) <- post okWorld bodyOnly {comments = NE.toList drafts, dryRun = False}
                    err <- assertLeft result
                    postExitCode err @?= 6
                    case err of
                        NotInDiff ((d, w) :| []) -> (d.index, w) @?= (2, why)
                        other -> assertFailure $ "expected one comment not in the diff, got " <> show other
                    writes calls @?= 0
                )
                [ ("{\"path\":\"src/a.rs\",\"line\":20,\"side\":\"RIGHT\",\"body\":\"x\"}", OutsideHunk)
                , ("{\"path\":\"big.bin\",\"line\":1,\"side\":\"RIGHT\",\"body\":\"x\"}", NoPatch)
                , ("{\"path\":\"src/b.rs\",\"line\":11,\"side\":\"RIGHT\",\"body\":\"x\"}", FileNotInDiff)
                , ("{\"path\":\"src/a.rs\",\"start_line\":13,\"start_side\":\"RIGHT\",\"line\":41,\"side\":\"RIGHT\",\"body\":\"x\"}", RangeAcrossHunks)
                ]
        , testCase "post-review-comment-privacy" $ do
            drafts <- assertRight $ parseComments "[{\"path\":\"src/a.rs\",\"line\":11,\"side\":\"RIGHT\",\"body\":\"ok\"},{\"path\":\"src/a.rs\",\"line\":12,\"side\":\"RIGHT\",\"body\":\"fine\\nas in Codename here\"}]"
            (result, _, calls) <- post okWorld bodyOnly {comments = NE.toList drafts, dryRun = False}
            err <- assertLeft result
            postExitCode err @?= 4
            assertContains "comment 2 line 2: as in Codename here" $ describePostReviewError err
            calls @?= []
        , testCase "post-review-comment-readback-mismatch" $ do
            input <- withComments bodyOnly
            (result, _, calls) <- post okWorld {quirks = [ShiftComment 2]} input
            err <- assertLeft result
            postExitCode err @?= 5
            let text = describePostReviewError err
            assertContains "comment 2 (src/a.rs:13 RIGHT, from line 12)" text
            assertNotContains "comment 1 " text
            [() | SubmittedReview {} <- calls] @?= []
        , testCase "post-review-body-only-unchanged" $ do
            (result, _, calls) <- post okWorld bodyOnly
            _ <- assertRight result
            [() | GotDiff _ <- calls] @?= []
            [new.comments | CreatedReview _ new <- calls] @?= [[]]
        , testCase "post-review-new-activity-refuses" $ do
            let long = T.replicate 300 "y"
                cases =
                    [ ("issue comment", okWorld {issueComments = Map.fromList [((upstream, n7), [issueComment 1 "bob" "cc @alice please look" (utc 10 5)])]})
                    , ("review", okWorld {reviews = Map.fromList [((upstream, n7), [(reviewBy 2 "carol" Commented (Just headSha) (utc 10 1)) {body = long, stale = False}])]})
                    , ("review comment", okWorld {reviews = Map.fromList [((upstream, n7), [(reviewBy 3 "dave" Commented (Just headSha) (utc 9 0)) {codeComments = 1}])], reviewComments = Map.fromList [((upstream, n7, ReviewId 3), [inlineBy "dave" (minutes 0 $ utc 10 0) "inline note"])]})
                    ]
            mapM_
                ( \(name, world) -> do
                    (result, _, calls) <- post world bodyOnly
                    err <- assertLeft result
                    (name :: Text, postExitCode err) @?= (name, 7)
                    writes calls @?= 0
                    let text = describePostReviewError err
                    case name of
                        "issue comment" -> do
                            assertContains "bob 2026-12-08T10:05:00Z https://forge.test/ic/1" text
                            assertContains "cc @alice please look" text
                        "review" -> do
                            assertContains (T.replicate 200 "y" <> "...") text
                            assertNotContains (T.replicate 201 "y") text
                        _ -> assertContains "dave 2026-12-08T10:00:00Z" text
                )
                cases
            -- The fetch failing: refused, nothing posted.
            let failing = okWorld {failOn = \case ListedIssueComments _ -> Just $ ServerError (apiPath ["issues"]) 502; _ -> Nothing}
            (unreadable, _, calls) <- post failing bodyOnly
            assertLeft unreadable >>= (@?= 7) . postExitCode
            writes calls @?= 0
        , testCase "post-review-seen-after" $ do
            let world =
                    okWorld
                        { issueComments =
                            Map.fromList
                                [((upstream, n7), [issueComment 1 "bob" "first" (utc 10 5), issueComment 2 "erin" "second" (utc 10 2)])]
                        }
            withC <- withComments bodyOnly
            mapM_
                ( \input -> do
                    (before, _, c1) <- post world input {seenAfter = Just $ minutes (-1) (utc 10 5)}
                    assertLeft before >>= (@?= 7) . postExitCode
                    writes c1 @?= 0
                    (at', _, c2) <- post world input {seenAfter = Just $ utc 10 5}
                    _ <- assertRight at'
                    writes c2 @?= 2
                )
                [bodyOnly, withC]
        , testCase "post-review-old-or-own-activity" $ do
            let world =
                    okWorld
                        { issueComments = Map.fromList [((upstream, n7), [issueComment 1 "bob" "old" (minutes (-1) (utc 10 0)), issueComment 2 "me" "ours" (utc 10 30)])]
                        , reviews = Map.fromList [((upstream, n7), [reviewBy 3 "me" Commented (Just headSha) (utc 10 30)])]
                        }
            (result, _, calls) <- post world bodyOnly
            _ <- assertRight result
            length [() | AskedUser <- calls] @?= 1
        ]


-- | Guards beyond the old script's tests.
guards :: TestTree
guards =
    testGroup
        "guards"
        [ testCase "a locked pull request is refused; unlocked posts (control)" $ do
            let locked = okWorld {pulls = Map.fromList [(upstream, [(pull 7 "author-b" Open headSha True) {locked = True}])]}
            (result, _, calls) <- post locked bodyOnly
            assertLeft result >>= (@?= PrLocked)
            writes calls @?= 0
        , testCase "approving or requesting changes on our own pull request is refused; commenting is not" $ do
            let own = okWorld {pulls = Map.fromList [(upstream, [pull 7 "me" Open headSha True])]}
            (approve, _, c1) <- post own bodyOnly {event = Approve, dryRun = False}
            assertLeft approve >>= (@?= CannotJudgeOwnPull Approve)
            (change, _, _) <- post own bodyOnly {event = RequestChanges, dryRun = False}
            assertLeft change >>= (@?= CannotJudgeOwnPull RequestChanges)
            writes c1 @?= 0
            (comment, _, _) <- post own bodyOnly
            _ <- assertRight comment
            pure ()
        , testCase "a pending review of ours stops the post: the forge would add to it" $ do
            let pending = (reviewBy 50 "me" PendingReview (Just headSha) (utc 9 0)) {submittedAt = Nothing}
                world = okWorld {reviews = Map.fromList [((upstream, n7), [pending])]}
            (result, _, calls) <- post world bodyOnly
            assertLeft result >>= (@?= PendingReviewExists (ReviewId 50))
            writes calls @?= 0
        , testCase "the head moving after the checks: nothing created" $ do
            (result, _, calls) <- post okWorld {quirks = [MoveHeadAfterReads 1 $ fullSha "eeeeeeee"]} bodyOnly
            err <- assertLeft result
            postExitCode err @?= 3
            writes calls @?= 0
        , testCase "the head moving after the create: not submitted, the pending review named" $ do
            (result, _, calls) <- post okWorld {quirks = [MoveHeadAfterReads 2 $ fullSha "eeeeeeee"]} bodyOnly
            err <- assertLeft result
            postExitCode err @?= 3
            assertContains "pending review 100 is left" $ describePostReviewError err
            [() | CreatedReview {} <- calls] @?= [()]
            [() | SubmittedReview {} <- calls] @?= []
        , testCase "a submitted review in another state is a read-back mismatch after posting" $ do
            (result, _, _) <- post okWorld {quirks = [SubmitAs Approved]} bodyOnly
            err <- assertLeft result
            err @?= ReadBackMismatch (ReviewId 100) AfterSubmit [StateDiffers Approved]
            assertContains "IS POSTED" $ describePostReviewError err
        , testCase "a failed create is exit 5: it may have happened" $ do
            (result, _, _) <- post okWorld {quirks = [WritesFail $ ServerError (apiPath ["x"]) 502]} bodyOnly
            assertLeft result >>= (@?= 5) . postExitCode
        , testCase "a dry run checks everything and writes nothing" $ do
            input <- withComments bodyOnly {dryRun = True}
            (result, _, calls) <- post okWorld input
            outcome <- assertRight result
            writes calls @?= 0
            case outcome of
                WouldPost plan -> length plan.review.comments @?= 3
                other -> assertFailure $ "expected a dry run, got " <> show other
            let text = renderOutcome Forgejo outcome
            assertContains "\"event\":\"PENDING\"" text
            assertContains "\"event\":\"COMMENT\"" text
        ]


-- | One post through the real interpreters: the local server plays the
-- forge, records what was sent, and the read-back passes.
throughTheServer :: TestTree
throughTheServer =
    testGroup
        "through the server"
        [ testCase "posts pending with the planned positions, submits with the event's spelling" $ do
            diff <- fixtureFile "pull.diff"
            input <- withComments bodyOnly
            handler <- newForge diff False
            result <- withFixture handler $ \port seen -> do
                client <- testClient port (Just testToken)
                (r, _) <- runEff $ runLogCollect $ http client $ postReview input
                requests <- seen
                let posts = [req | req <- requests, req.method == "POST"]
                map (.path) posts
                    @?= [ ["api", "v1", "repos", "upstream", "game", "pulls", "7", "reviews"]
                        , ["api", "v1", "repos", "upstream", "game", "pulls", "7", "reviews", "100"]
                        ]
                case posts of
                    [create, submit] -> do
                        sent <- assertRight $ Aeson.eitherDecode create.body
                        field "event" sent @?= Just (Aeson.String "PENDING")
                        field "commit_id" sent @?= Just (Aeson.String "abcdef1200000000000000000000000000000001")
                        comments <- maybe (assertFailure "no comments sent") pure $ field "comments" sent
                        comments
                            @?= Aeson.toJSON
                                [ position "Try:\n\n```suggestion\nadded eleven\n```" 11 0 0
                                , position "two lines" 12 0 1
                                , position "old line" 0 40 0
                                ]
                        submitted <- assertRight $ Aeson.eitherDecode submit.body
                        field "event" submitted @?= Just (Aeson.String "COMMENT")
                    _ -> assertFailure "expected two POSTs"
                pure r
            outcome <- assertRight result
            renderOutcome Forgejo outcome @?= "COMMENTED https://forge.test/review/100\n"
        , testCase "a POST that gets 503 is not retried" $ do
            diff <- fixtureFile "pull.diff"
            handler <- newForge diff True
            withFixture handler $ \port seen -> do
                client <- testClient port (Just testToken)
                (r, _) <- runEff $ runLogCollect $ http client $ postReview bodyOnly
                assertLeft r >>= (@?= 5) . postExitCode
                requests <- seen
                length [() | req <- requests, req.method == "POST"] @?= 1
        ]
  where
    http client =
        runServerHttp client
            . runPullsHttp client
            . runIssuesHttp client
            . runReviewsHttp client
            . runReviewWritesHttp client
    field key = \case
        Aeson.Object o -> KeyMap.lookup key o
        _ -> Nothing
    position :: Text -> Int -> Int -> Int -> Value
    position body new old extra =
        object
            [ "path" .= ("src/a.rs" :: Text)
            , "body" .= body
            , "new_position" .= new
            , "old_position" .= old
            , "extra_lines_count" .= extra
            ]


-- | A forge on the local server holding PR 7 at 'headSha' by @author-b@,
-- read by @me@: it answers the reads, takes a create (or answers every
-- POST with 503), and plays back the review from what was sent.
newForge :: LBS.ByteString -> Bool -> IO (Recorded -> IO Response)
newForge diff failPosts = do
    stored <- newTVarIO Nothing
    pure $ \req -> case (req.method, drop 2 req.path) of
        ("GET", ["user"]) -> ok $ object ["login" .= ("me" :: Text)]
        ("GET", ["repos", "upstream", "game", "pulls", "7"]) -> ok pullJson
        ("GET", ["repos", "upstream", "game", "pulls", "7.diff"]) ->
            pure $ responseLBS status200 [("content-type", "text/plain; charset=utf-8")] diff
        ("GET", ["repos", "upstream", "game", "issues", "7", "comments"]) -> listing []
        ("GET", ["repos", "upstream", "game", "pulls", "7", "reviews"]) ->
            readTVarIO stored >>= listing . maybe [] (\r -> [reviewJson r])
        ("POST", _) | failPosts -> pure $ jsonReply status503 [] "{}"
        ("POST", ["repos", "upstream", "game", "pulls", "7", "reviews"]) -> do
            sent <- either fail pure $ Aeson.eitherDecode req.body
            let review = Stored {state = "PENDING", sent, body = textField "body" sent}
            atomically $ writeTVar stored $ Just review
            ok $ reviewJson review
        ("POST", ["repos", "upstream", "game", "pulls", "7", "reviews", "100"]) -> do
            submit <- either fail pure $ Aeson.eitherDecode req.body
            atomically $ modifyTVar' stored $ fmap $ \r -> r {state = textField "event" submit, body = textField "body" submit, sent = r.sent}
            readTVarIO stored >>= maybe (pure missing) (ok . reviewJson)
        ("GET", ["repos", "upstream", "game", "pulls", "7", "reviews", "100"]) ->
            readTVarIO stored >>= maybe (pure missing) (ok . reviewJson)
        ("GET", ["repos", "upstream", "game", "pulls", "7", "reviews", "100", "comments"]) ->
            readTVarIO stored >>= listing . maybe [] commentsJson
        _ -> pure missing
  where
    ok :: Value -> IO Response
    ok = pure . jsonReply status200 [] . Aeson.encode
    listing :: [Value] -> IO Response
    listing items = pure $ jsonReply status200 [("x-total-count", BC.pack $ show $ length items)] $ Aeson.encode items
    missing = jsonReply status404 [] "{\"message\":\"not found\"}"
    textField key v = case v of
        Aeson.Object o | Just (Aeson.String t) <- KeyMap.lookup key o -> t
        _ -> ""
    pullJson =
        object
            [ "number" .= (7 :: Int)
            , "title" .= ("A change" :: Text)
            , "user" .= object ["login" .= ("author-b" :: Text)]
            , "state" .= ("open" :: Text)
            , "merged" .= False
            , "is_locked" .= False
            , "body" .= ("A description." :: Text)
            , "draft" .= False
            , "html_url" .= ("https://forge.test/pulls/7" :: Text)
            , "mergeable" .= True
            , "requested_reviewers" .= Aeson.Null
            , "labels" .= Aeson.Null
            , "base" .= object ["ref" .= ("main" :: Text)]
            , "head"
                .= object
                    [ "ref" .= ("topic" :: Text)
                    , "sha" .= renderSha headSha
                    , "repo" .= object ["owner" .= object ["login" .= ("author-b" :: Text)], "name" .= ("game" :: Text)]
                    ]
            ]
    reviewJson r =
        object
            [ "id" .= (100 :: Int)
            , "user" .= object ["login" .= ("me" :: Text)]
            , "team" .= Aeson.Null
            , "state" .= r.state
            , "body" .= T.replace "\n" "\r\n" r.body
            , "commit_id" .= textField "commit_id" r.sent
            , "stale" .= False
            , "dismissed" .= False
            , "comments_count" .= length (commentsJson r)
            , "submitted_at" .= ("2026-12-08T11:00:00Z" :: Text)
            , "html_url" .= ("https://forge.test/review/100" :: Text)
            ]
    commentsJson r = case r.sent of
        Aeson.Object o | Just (Aeson.Array cs) <- KeyMap.lookup "comments" o -> zipWith comment [1 :: Int ..] (toList cs)
        _ -> []
    comment i c =
        let num key = case c of
                Aeson.Object o | Just v <- KeyMap.lookup key o -> v
                _ -> Aeson.Number 0
         in object
                [ "id" .= (1000 + i)
                , "pull_request_review_id" .= (100 :: Int)
                , "user" .= object ["login" .= ("me" :: Text)]
                , "body" .= T.replace "\n" "\r\n" (textField "body" c)
                , "path" .= textField "path" c
                , "position" .= num "new_position"
                , "original_position" .= num "old_position"
                , "extra_lines_count" .= num "extra_lines_count"
                , "created_at" .= ("2026-12-08T11:00:00Z" :: Text)
                , "html_url" .= ("https://forge.test/rc/" <> T.pack (show i))
                ]


-- | What the local forge holds of the created review.
data Stored = Stored
    { state :: Text
    , sent :: Value
    , body :: Text
    }


-- | Run the post on the fakes.
post :: World -> PostInput -> IO (Either PostReviewError PostOutcome, World, [FakeCall])
post world input = do
    let ran@(result, _, _) = runPureEff $ runFake world $ program input
    ran <$ assertPrintsAscii describePostReviewError (renderOutcome world.forge) result


program
    :: PostInput
    -> Eff '[State World, State [FakeCall]] (Either PostReviewError PostOutcome)
program input =
    runServerFake $
        runPullsFake $
            runIssuesFake $
                runReviewsFake $
                    runReviewWritesFake $
                        postReview input


-- | The writes among the calls.
writes :: [FakeCall] -> Int
writes calls = length [() | CreatedReview {} <- calls] + length [() | SubmittedReview {} <- calls]


n7 :: ForgeNumber
n7 = ForgeNumber 7


-- | The head the reviewer read.
headSha :: Sha
headSha = fullSha "abcdef12"


-- | 'headSha''s first 7 digits, as the command line gives it.
prefix :: ShaPrefix
prefix = shaPrefix "abcdef1"


shaPrefix :: Text -> ShaPrefix
shaPrefix = either (error . T.unpack) id . mkShaPrefix


term :: Text -> Term
term = either (error . T.unpack) id . mkTerm


-- | PR 7 by someone else, open at 'headSha', its diff the fixture's; we
-- are @me@; nobody has commented.
okWorld :: World
okWorld =
    emptyWorld
        { user = Right $ Login "me"
        , pulls = Map.fromList [(upstream, [pull 7 "author-b" Open headSha True])]
        , diffs = Map.fromList [((upstream, n7), fixtureDiff)]
        }


-- | The fixture diff's text (as 'okWorld' holds it).
fixtureDiff :: Text
fixtureDiff =
    T.unlines
        [ "diff --git a/src/a.rs b/src/a.rs"
        , "index 1111111aa..2222222bb 100644"
        , "--- a/src/a.rs"
        , "+++ b/src/a.rs"
        , "@@ -10,3 +10,4 @@ fn x() {"
        , " ctx10"
        , "+added11"
        , " ctx12"
        , " ctx13"
        , "@@ -40,2 +41,2 @@ fn y() {"
        , "-old40"
        , "+new41"
        , " ctx42"
        , "\\ No newline at end of file"
        , "diff --git a/big.bin b/big.bin"
        , "index 3333333aa..4444444bb 100644"
        , "Binary files a/big.bin and b/big.bin differ"
        ]


-- | A COMMENT on PR 7 at 'prefix', body written at 10:00, no comments.
bodyOnly :: PostInput
bodyOnly =
    PostInput
        { repo = upstream
        , number = n7
        , event = Comment
        , expectedHead = prefix
        , body = "Looks fine.\n\nOne nit.\n"
        , bodyWrittenAt = utc 10 0
        , comments = []
        , seenAfter = Nothing
        , terms = [term "Private/", term "Codename"]
        , dryRun = False
        }


-- | The input with the old test's three comments.
withComments :: PostInput -> IO PostInput
withComments input = do
    drafts <- assertRight $ parseComments cOk
    pure input {comments = NE.toList drafts, dryRun = input.dryRun}


-- | The old test's C_OK: a suggestion on an added line, a two-line range,
-- a removed line.
cOk :: LBS.ByteString
cOk =
    "[{\"path\":\"src/a.rs\",\"line\":11,\"side\":\"RIGHT\",\"body\":\"Try:\\n\\n```suggestion\\nadded eleven\\n```\"},\n\
    \ {\"path\":\"src/a.rs\",\"start_line\":12,\"start_side\":\"RIGHT\",\"line\":13,\"side\":\"RIGHT\",\"body\":\"two lines\"},\n\
    \ {\"path\":\"src/a.rs\",\"line\":40,\"side\":\"LEFT\",\"body\":\"old line\"}]"


-- | The plan 'bodyOnly' with 'cOk' makes on 'okWorld'.
okPlan :: IO Plan
okPlan = do
    input <- withComments bodyOnly {event = Approve, dryRun = True}
    (result, _, _) <- post okWorld input
    assertRight result >>= \case
        WouldPost plan -> pure plan
        other -> assertFailure $ "expected a plan, got " <> show other


-- | A diff-line comment of ours in review 99.
postedComment :: Natural -> Text -> PostedLine -> Natural -> Text -> ReviewComment
postedComment i path line extra body = lineComment i 99 "me" path line extra body (utc 11 0)


-- | Someone's diff-line comment in review 3.
inlineBy :: Text -> UTCTime -> Text -> ReviewComment
inlineBy who at body = lineComment 1 3 who "src/a.rs" (OnNewLine 11) 0 body at


-- | A comment draft on a line of a file.
draft :: Int -> Text -> Natural -> DraftComment
draft index path line = DraftComment {index, target = CommentTarget {path, side = NewSide, line, start = Nothing}, body = "x"}


withBody :: DraftComment -> Text -> DraftComment
withBody d body = d {body, index = d.index}
