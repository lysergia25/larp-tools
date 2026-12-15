{- | @review request@ and @review dismiss@. The request rule is tested as
units and as properties over generated review histories (against a model
written apart from the code, under shuffling and decoys); every refusal
and read-back mismatch runs on the fake forge beside a positive control;
and both commands run through the real interpreters on the local server,
which checks the payloads, that a 403 is "not permitted for this
account" (exit 3), and that no POST is retried.
-}
module LarpTools.Review.RequestTest
    ( tests
    ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Effectful (runEff, runPureEff)
import Hedgehog (Gen, forAll, property, (===))
import Network.HTTP.Types (status201, status403, status503)
import Network.Wai (Response)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertLeft, assertPrintsAscii, assertRight)
import LarpTools.Build (fullSha, pull, reviewBy, utc)
import LarpTools.Build qualified as Build
import LarpTools.Fake
    ( FakeCall (..)
    , World (..)
    , WriteQuirk (..)
    , emptyWorld
    , onGitHub
    , runFake
    , runLogCollect
    , runPullsFake
    , runReviewerWritesFake
    , runReviewsFake
    , runServerFake
    )
import LarpTools.Fixture (Recorded (..), jsonReply, testClient, testToken, withFixture)
import LarpTools.Forge.Effect.Pulls (runPullsHttp)
import LarpTools.Forge.Effect.ReviewerWrites (runReviewerWritesHttp)
import LarpTools.Forge.Effect.Reviews (runReviewsHttp)
import LarpTools.Forge.Effect.Server (runServerHttp)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Pull (PrState (..), PullRequest (..))
import LarpTools.Forge.Review (Review (..), ReviewId (..), ReviewState (..), Reviewer (..))
import LarpTools.Forge.Types (ForgeNumber (..), Login (..), RepoRef, Sha, TeamName (..), apiPath)
import LarpTools.Replies (listing, missing, ok, pullReply, reviewReply)
import LarpTools.Review.Dismiss
    ( DismissError (AlreadyDismissed, NotAVerdict, NotDismissedAfter, NotOurs)
    , DismissInput (..)
    , DismissOutcome (..)
    , describeDismissError
    , dismiss
    , dismissExitCode
    , renderDismissOutcome
    )
import LarpTools.Review.Dismiss qualified as DI (DismissInput (..))
import LarpTools.Review.Dismiss qualified as Dismiss
import LarpTools.Review.Privacy (Term, mkTerm)
import LarpTools.Review.Request
    ( Refusal (..)
    , RequestError (..)
    , RequestInput (..)
    , RequestMismatch (..)
    , RequestOutcome (..)
    , describeRequestError
    , latestVerdict
    , renderRequestOutcome
    , requestExitCode
    , requestReview
    , requestVerdict
    )
import LarpTools.Review.Request qualified as RQ (RequestInput (..))


tests :: TestTree
tests =
    testGroup
        "Review.Request"
        [ rule
        , properties
        , requestScenarios
        , dismissScenarios
        , gitHubScenarios
        , throughTheServer
        ]


-- | On GitHub (the fake following its ways): requests are not reviews,
-- so being listed is the read-back; a dismissed review is
-- @DISMISSED@, a dismissed verdict.
gitHubScenarios :: TestTree
gitHubScenarios =
    testGroup
        "on GitHub (fake)"
        [ testCase "asked: listed as requested, no review made; the read-back passes" $ do
            (result, world, calls) <- requestOn (onGitHub okWorld) ghRequest
            outcome <- assertRight result
            renderRequestOutcome outcome @?= "REQUESTED alice bob https://forge.test/pulls/7\n"
            sends calls @?= 1
            Map.findWithDefault [] (upstreamRepo, n7) world.reviews @?= []
        , testCase "the same world read back as Forgejo's would fail (control): its latest verdict is no request" $ do
            (result, _, _) <- requestOn (onGitHub okWorld) requestInput
            assertLeft result >>= \case
                ReadBackMismatch ms -> ms @?= [NotRequested alice Nothing, NotRequested (Login "bob") Nothing]
                other -> assertFailure $ "expected a read-back mismatch, got " <> show other
        , testCase "a DISMISSED review is a dismissed verdict: re-asked with --dismissed-by-push; a live approval still refused" $ do
            let dismissedOne = (reviewBy 5 "alice" DismissedVerdict (Just headSha) (utc 9 0)) {dismissed = True}
                world = (onGitHub okWorld) {reviews = Map.fromList [((upstreamRepo, n7), [dismissedOne])]}
            (asked, _, _) <- requestOn world ghRequest {RQ.users = alice :| [], RQ.dismissedByPush = True}
            void $ assertRight asked
            let live = (onGitHub okWorld) {reviews = Map.fromList [((upstreamRepo, n7), [reviewBy 5 "alice" Approved (Just headSha) (utc 9 0)])]}
            (refused, _, calls) <- requestOn live ghRequest {RQ.users = alice :| []}
            assertLeft refused >>= (@?= Refused ((alice, LiveApproval (ReviewId 5)) :| []))
            sends calls @?= 0
        , testCase "dismissing on GitHub: the review reads back DISMISSED; dismissing it again is refused" $ do
            (result, world, _) <- dismissOn (onGitHub ourWorld) dismissInput
            void $ assertRight result
            map (\r -> (r.state, r.dismissed)) (Map.findWithDefault [] (upstreamRepo, n7) world.reviews) @?= [(DismissedVerdict, True)]
            (again, _, calls) <- dismissOn world dismissInput
            assertLeft again >>= (@?= AlreadyDismissed)
            dismissals calls @?= 0
        ]
  where
    ghRequest = requestInput {RQ.forge = GitHub}


rule :: TestTree
rule =
    testGroup
        "the rule"
        [ testCase "a live approval is refused; stale, dismissed, a change request or nothing is asked (controls)" $ do
            requestVerdict False (Just approval) @?= Left (LiveApproval $ ReviewId 5)
            mapM_
                ((@?= Right ()) . requestVerdict False)
                [Just approval {stale = True}, Just approval {dismissed = True}, Just changes, Nothing]
        , testCase "--dismissed-by-push: only a stale or dismissed approval or change request" $ do
            mapM_
                ((@?= Right ()) . requestVerdict True . Just)
                [approval {stale = True}, approval {dismissed = True}, changes {stale = True}]
            requestVerdict True (Just approval) @?= Left (NotDismissedByPush $ Just (ReviewId 5, Approved))
            requestVerdict True Nothing @?= Left (NotDismissedByPush Nothing)
            requestVerdict True (Just request) @?= Left (NotDismissedByPush $ Just (ReviewId 7, ReviewRequested))
        , testCase "the latest verdict skips comments and pending reviews, and goes by id, not by order" $ do
            let comment = reviewBy 9 "alice" Commented Nothing (utc 11 0)
                pending = (reviewBy 10 "alice" PendingReview Nothing (utc 11 0)) {submittedAt = Nothing}
            latestVerdict alice [comment, approval, pending] @?= Just approval
            latestVerdict alice [request, approval] @?= Just request
            latestVerdict alice [approval {reviewer = ByUser (Login "bob")}] @?= Nothing
        ]
  where
    approval = reviewBy 5 "alice" Approved (Just headSha) (utc 9 0)
    changes = reviewBy 6 "alice" ChangesRequested (Just headSha) (utc 9 0)
    request = (reviewBy 7 "alice" ReviewRequested Nothing (utc 9 0)) {submittedAt = Nothing}


properties :: TestTree
properties =
    testGroup
        "over generated histories"
        [ testProperty "the verdict matches a model of the rule" $ property $ do
            history <- forAll genHistory
            flag <- forAll Gen.bool
            requestVerdict flag (latestVerdict alice history) === model flag history
        , testProperty "shuffling the history changes nothing" $ property $ do
            history <- forAll genHistory
            shuffled <- forAll $ Gen.shuffle history
            flag <- forAll Gen.bool
            requestVerdict flag (latestVerdict alice shuffled) === requestVerdict flag (latestVerdict alice history)
        , testProperty "others' reviews, and comments, never change the verdict" $ property $ do
            history <- forAll genHistory
            flag <- forAll Gen.bool
            let alices = [r | r <- history, r.reviewer == ByUser alice, r.state /= Commented]
            requestVerdict flag (latestVerdict alice history) === requestVerdict flag (latestVerdict alice alices)
        , testProperty "a new live approval is always refused; a new dismissed one never (without the flag)" $ property $ do
            history <- forAll genHistory
            let next = 1 + maximum (0 : [i | r <- history, let ReviewId i = r.reviewId])
                live = (reviewBy next "alice" Approved (Just headSha) (utc 12 0)) {stale = False, dismissed = False}
            requestVerdict False (latestVerdict alice $ history <> [live]) === Left (LiveApproval $ ReviewId next)
            requestVerdict False (latestVerdict alice $ history <> [live {dismissed = True}]) === Right ()
        ]
  where
    -- The rule as written in the brief, by a fold rather than a sort.
    model flag history =
        let verdicts = [r | r <- history, r.reviewer == ByUser alice, r.state `elem` [Approved, ChangesRequested, ReviewRequested, DismissedVerdict]]
            latest = foldr (\r acc -> maybe (Just r) (\a -> Just $ if r.reviewId > a.reviewId then r else a) acc) Nothing verdicts
         in case (flag, latest) of
                (False, Just r) | r.state == Approved, not (r.stale || r.dismissed) -> Left $ LiveApproval r.reviewId
                (False, _) -> Right ()
                (True, Just r) | r.state /= ReviewRequested, r.stale || r.dismissed -> Right ()
                (True, other) -> Left $ NotDismissedByPush $ (\r -> (r.reviewId, r.state)) <$> other


-- | Reviews by alice (the one asked), bob and a team, in any state, with
-- unique ids in a random order.
genHistory :: Gen [Review]
genHistory = do
    n <- Gen.int (Range.linear 0 8)
    ids <- Gen.shuffle [1 .. fromIntegral n]
    mapM one ids
  where
    one i = do
        reviewer <- Gen.element [ByUser alice, ByUser alice, ByUser (Login "bob"), ByTeam (TeamName "core")]
        state <- Gen.enumBounded
        stale <- Gen.bool
        dismissed <- Gen.bool
        pure (reviewBy i "x" state (Just headSha) (utc 9 0)) {reviewer, stale, dismissed}


requestScenarios :: TestTree
requestScenarios =
    testGroup
        "request on the fake forge"
        [ testCase "asked: the forge lists them and their latest verdict is a request" $ do
            (result, world, calls) <- requestOn okWorld requestInput
            outcome <- assertRight result
            renderRequestOutcome outcome @?= "REQUESTED alice bob https://forge.test/pulls/7\n"
            [us | RequestedReviews _ us <- calls] @?= [[alice, Login "bob"]]
            [p.requestedReviewers | p <- Map.findWithDefault [] upstreamRepo world.pulls] @?= [[alice, Login "bob"]]
        , testCase "a live approval is refused, nothing sent; with the flag and a dismissed one it is asked" $ do
            let live = okWorld {reviews = Map.fromList [((upstreamRepo, n7), [reviewBy 5 "alice" Approved (Just headSha) (utc 9 0)])]}
            (refused, _, calls) <- requestOn live requestInput
            err <- assertLeft refused
            err @?= Refused ((alice, LiveApproval (ReviewId 5)) :| [])
            requestExitCode err @?= 3
            assertContains "asking again would void it" $ describeRequestError err
            sends calls @?= 0
            let dismissedOne = okWorld {reviews = Map.fromList [((upstreamRepo, n7), [(reviewBy 5 "alice" Approved (Just headSha) (utc 9 0)) {dismissed = True}])]}
            (asked, _, _) <- requestOn dismissedOne requestInput {users = alice :| [], dismissedByPush = True}
            _ <- assertRight asked
            pure ()
        , testCase "every refused user is named; the author cannot be asked; a closed pull request is refused" $ do
            let world = okWorld {reviews = Map.fromList [((upstreamRepo, n7), [reviewBy 5 "alice" Approved (Just headSha) (utc 9 0)])]}
            (result, _, _) <- requestOn world requestInput {users = alice :| [Login "author-b"]}
            assertLeft result >>= (@?= Refused ((alice, LiveApproval (ReviewId 5)) :| [(Login "author-b", IsAuthor)]))
            (closed, _, calls) <- requestOn okWorld {pulls = Map.fromList [(upstreamRepo, [pull 7 "author-b" Closed headSha True])]} requestInput
            assertLeft closed >>= (@?= NotOpen Closed)
            sends calls @?= 0
        , testCase "the forge answering but storing nothing: a read-back mismatch, exit 5" $ do
            (result, _, _) <- requestOn okWorld {quirks = [RequestsIgnored]} requestInput {users = alice :| []}
            err <- assertLeft result
            err @?= ReadBackMismatch [NotListed alice, NotRequested alice Nothing]
            requestExitCode err @?= 5
        , testCase "a 403 is not permitted for this account, exit 3; no clear answer is exit 5" $ do
            let refuse failure = okWorld {failOn = \case RequestedReviews {} -> Just failure; _ -> Nothing}
            (r403, _, _) <- requestOn (refuse $ Forbidden (apiPath ["requested_reviewers"]) "permission reduction prevented review request change") requestInput
            e403 <- assertLeft r403
            requestExitCode e403 @?= 3
            assertContains "not permitted for this account" $ describeRequestError e403
            (r502, _, _) <- requestOn (refuse $ ServerError (apiPath ["x"]) 502) requestInput
            assertLeft r502 >>= (@?= 5) . requestExitCode
        , testCase "a dry run sends nothing and shows the POST" $ do
            (result, _, calls) <- requestOn okWorld requestInput {RQ.dryRun = True}
            outcome <- assertRight result
            sends calls @?= 0
            case outcome of
                WouldRequest _ -> pure ()
                other -> assertFailure $ show other
            assertContains "{\"reviewers\":[\"alice\",\"bob\"]}" $ renderRequestOutcome outcome
        ]


dismissScenarios :: TestTree
dismissScenarios =
    testGroup
        "dismiss on the fake forge"
        [ testCase "an approval on our open pull request: dismissed, read back so" $ do
            (result, _, calls) <- dismissOn ourWorld dismissInput
            outcome <- assertRight result
            renderDismissOutcome Forgejo outcome @?= "DISMISSED 5 https://forge.test/r/5\n"
            [(rid, m) | DismissedReview _ rid m <- calls] @?= [(ReviewId 5, dismissInput.message)]
        , testCase "not ours, closed, a comment review, already dismissed: refused, nothing sent" $
            mapM_
                ( \(world, want) -> do
                    (result, _, calls) <- dismissOn world dismissInput
                    err <- assertLeft result
                    err @?= want
                    dismissExitCode err @?= 3
                    dismissals calls @?= 0
                )
                [ (ourWorld {pulls = Map.fromList [(upstreamRepo, [pull 7 "author-b" Open headSha True])]}, NotOurs (Login "author-b"))
                , (ourWorld {pulls = Map.fromList [(upstreamRepo, [pull 7 "me" Merged headSha True])]}, Dismiss.NotOpen Merged)
                , (withReview $ reviewBy 5 "alice" Commented (Just headSha) (utc 9 0), NotAVerdict Commented)
                , (withReview $ (reviewBy 5 "alice" Approved (Just headSha) (utc 9 0)) {dismissed = True}, AlreadyDismissed)
                ]
        , testCase "an empty, wrapped or private message: refused before any request" $
            mapM_
                ( \(message, code) -> do
                    (result, _, calls) <- dismissOn ourWorld dismissInput {message}
                    assertLeft result >>= (@?= code) . dismissExitCode
                    calls @?= []
                )
                [(" \n", 2), ("a wrapped\nmessage\n", 2), ("see ~/Private/x\n", 4)]
        , testCase "a 403 (not an admin) is not permitted for this account, exit 3" $ do
            let refuse = ourWorld {failOn = \case DismissedReview {} -> Just $ Forbidden (apiPath ["dismissals"]) "Must be repo admin"; _ -> Nothing}
            (result, _, _) <- dismissOn refuse dismissInput
            err <- assertLeft result
            dismissExitCode err @?= 3
            assertContains "not permitted for this account (the forge said: Must be repo admin)" $ describeDismissError err
        , testCase "the forge answering but not dismissing: exit 5" $ do
            (result, _, _) <- dismissOn ourWorld {quirks = [DismissalsIgnored]} dismissInput
            assertLeft result >>= (@?= NotDismissedAfter)
        , testCase "a dry run sends nothing" $ do
            (result, _, calls) <- dismissOn ourWorld dismissInput {DI.dryRun = True}
            outcome <- assertRight result
            dismissals calls @?= 0
            case outcome of
                WouldDismiss _ -> assertContains "\"priors\":false" $ renderDismissOutcome Forgejo outcome
                other -> assertFailure $ show other
        ]
  where
    withReview r = ourWorld {reviews = Map.fromList [((upstreamRepo, n7), [r])]}


throughTheServer :: TestTree
throughTheServer =
    testGroup
        "through the server"
        [ testCase "request: the payload, then the pull request and reviews read back" $ do
            store <- newTVarIO []
            withFixture (server store Nothing) $ \port seen -> do
                client <- testClient port (Just testToken)
                (result, _) <- runEff $ runLogCollect $ runPullsHttp client . runReviewsHttp client . runReviewerWritesHttp client $ requestReview requestInput
                _ <- assertRight result
                requests <- seen
                [(r.path, Aeson.eitherDecode r.body) | r <- requests, r.method == "POST"]
                    @?= [(pullPath <> ["requested_reviewers"], Right $ Aeson.object ["reviewers" Aeson..= (["alice", "bob"] :: [Text])])]
        , testCase "request and dismiss: a 403 is not permitted for this account, exit 3, sent once; a 503 is not retried" $
            mapM_
                ( \(reply, code) -> do
                    store <- newTVarIO [reviewBy 5 "alice" Approved (Just headSha) (utc 9 0)]
                    withFixture (server store $ Just reply) $ \port seen -> do
                        client <- testClient port (Just testToken)
                        (requested, _) <-
                            runEff $
                                runLogCollect $
                                    runPullsHttp client . runReviewsHttp client . runReviewerWritesHttp client $
                                        requestReview requestInput {users = Login "bob" :| []}
                        assertLeft requested >>= (@?= code) . requestExitCode
                        (dismissed, _) <-
                            runEff $
                                runLogCollect $
                                    runServerHttp client . runPullsHttp client . runReviewsHttp client . runReviewerWritesHttp client $
                                        dismiss dismissInput
                        err <- assertLeft dismissed
                        dismissExitCode err @?= code
                        requests <- seen
                        length [() | r <- requests, r.method == "POST"] @?= 2
                )
                [ (jsonReply status403 [] "{\"message\":\"Must be repo admin\"}", 3)
                , (jsonReply status503 [] "{}", 5)
                ]
        , testCase "dismiss: the payload, then the review read back as dismissed" $ do
            store <- newTVarIO [reviewBy 5 "alice" Approved (Just headSha) (utc 9 0)]
            withFixture (server store Nothing) $ \port seen -> do
                client <- testClient port (Just testToken)
                (result, _) <-
                    runEff $
                        runLogCollect $
                            runServerHttp client . runPullsHttp client . runReviewsHttp client . runReviewerWritesHttp client $
                                dismiss dismissInput
                _ <- assertRight result
                requests <- seen
                [(r.path, Aeson.eitherDecode r.body) | r <- requests, r.method == "POST"]
                    @?= [
                            ( pullPath <> ["reviews", "5", "dismissals"]
                            , Right $ Aeson.object ["message" Aeson..= dismissInput.message, "priors" Aeson..= False]
                            )
                        ]
        ]


-- | A local forge with our PR 7 (by @me@ when dismissing, the reviews in
-- the store); a POST fails with the given reply when there is one.
server :: TVar [Review] -> Maybe Response -> Recorded -> IO Response
server store failPosts r = case (r.method, drop 2 r.path) of
    ("GET", ["user"]) -> pure $ ok $ Aeson.object ["login" Aeson..= ("me" :: Text)]
    ("GET", ["repos", "upstream", "game", "pulls", "7"]) -> do
        reviews <- readTVarIO store
        let requested = [who | rv <- reviews, rv.state /= Commented, not rv.dismissed, ByUser who <- [rv.reviewer]]
        pure $ ok $ pullReply (pull 7 "me" Open headSha True) {requestedReviewers = requested}
    ("GET", ["repos", "upstream", "game", "pulls", "7", "reviews"]) -> listing . map reviewReply <$> readTVarIO store
    ("GET", ["repos", "upstream", "game", "pulls", "7", "reviews", rid]) ->
        maybe missing (ok . reviewReply) . lookupReview rid <$> readTVarIO store
    ("POST", _) | Just reply <- failPosts -> pure reply
    ("POST", ["repos", "upstream", "game", "pulls", "7", "requested_reviewers"]) -> case Aeson.eitherDecode r.body of
        Right (Aeson.Object o) | Just (Aeson.Array users) <- KeyMap.lookup "reviewers" o -> do
            let made = [(reviewBy i "x" ReviewRequested Nothing (utc 11 0)) {reviewer = ByUser (Login u), submittedAt = Nothing} | (i, Aeson.String u) <- zip [20 ..] (foldr (:) [] users)]
            atomically $ modifyTVar' store (<> made)
            pure $ jsonReply status201 [] $ Aeson.encode $ map reviewReply made
        _ -> pure missing
    ("POST", ["repos", "upstream", "game", "pulls", "7", "reviews", rid, "dismissals"]) -> do
        atomically $ modifyTVar' store $ map $ \rv -> if idIs rid rv then rv {dismissed = True} else rv
        maybe missing (ok . reviewReply) . lookupReview rid <$> readTVarIO store
    _ -> pure missing
  where
    lookupReview rid = foldr (\rv acc -> if idIs rid rv then Just rv else acc) Nothing
    idIs rid rv = T.pack (show rv.reviewId.unReviewId) == rid


requestOn :: World -> RequestInput -> IO (Either RequestError RequestOutcome, World, [FakeCall])
requestOn world input = do
    let ran@(result, _, _) = runPureEff $ runFake world $ runPullsFake $ runReviewsFake $ runReviewerWritesFake $ requestReview input
    ran <$ assertPrintsAscii describeRequestError renderRequestOutcome result


dismissOn :: World -> DismissInput -> IO (Either DismissError DismissOutcome, World, [FakeCall])
dismissOn world input = do
    let ran@(result, _, _) = runPureEff $ runFake world $ runServerFake $ runPullsFake $ runReviewsFake $ runReviewerWritesFake $ dismiss input
    ran <$ assertPrintsAscii describeDismissError (renderDismissOutcome world.forge) result


sends :: [FakeCall] -> Int
sends calls = length [() | RequestedReviews {} <- calls]


dismissals :: [FakeCall] -> Int
dismissals calls = length [() | DismissedReview {} <- calls]


-- | PR 7 by @author-b@, open, no reviews; we are @me@.
okWorld :: World
okWorld = emptyWorld {user = Right $ Login "me", pulls = Map.fromList [(upstreamRepo, [pull 7 "author-b" Open headSha True])]}


-- | Our PR 7 with alice's live approval, review 5.
ourWorld :: World
ourWorld =
    okWorld
        { pulls = Map.fromList [(upstreamRepo, [pull 7 "me" Open headSha True])]
        , reviews = Map.fromList [((upstreamRepo, n7), [reviewBy 5 "alice" Approved (Just headSha) (utc 9 0)])]
        }


requestInput :: RequestInput
requestInput = RequestInput {forge = Forgejo, repo = upstreamRepo, number = n7, users = alice :| [Login "bob"], dismissedByPush = False, dryRun = False}


dismissInput :: DismissInput
dismissInput =
    DismissInput
        { repo = upstreamRepo
        , number = n7
        , review = ReviewId 5
        , message = "@alice this approval read the stack as a duplicate; it is not: #12 lands first, and this builds on it.\n"
        , terms = testTerms
        , dryRun = False
        }


alice :: Login
alice = Login "alice"


n7 :: ForgeNumber
n7 = ForgeNumber 7


headSha :: Sha
headSha = fullSha "abcdef12"


pullPath :: [Text]
pullPath = ["api", "v1", "repos", "upstream", "game", "pulls", "7"]


testTerms :: [Term]
testTerms = map (either (error . T.unpack) id . mkTerm) ["Private/", "Codename"]


-- | The repository tests use as upstream.
upstreamRepo :: RepoRef
upstreamRepo = Build.upstream
