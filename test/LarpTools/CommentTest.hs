{- | @comment@. The decisions (the body checks, the plan, the read-back
comparison, exit codes) are tested without fakes; every refusal and
read-back mismatch runs on the fake forge beside a positive control; and
a comment runs through the real interpreters on the local server, which
checks what was sent and that the POST is not retried.
-}
module LarpTools.CommentTest
    ( tests
    ) where

import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Data.Text (Text)
import Effectful (runEff, runPureEff)
import Network.HTTP.Types (status403, status503)
import Network.Wai (Response)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Assert (assertContains, assertLeft, assertPrintsAscii, assertRight)
import LarpTools.Build (fullSha, issueComment, lineComment, pull, reviewBy, utc)
import LarpTools.Build qualified as Build
import LarpTools.Comment
    ( CommentError (..)
    , CommentFacts (..)
    , CommentInput (..)
    , CommentMismatch (..)
    , CommentOutcome (..)
    , CommentPlan (..)
    , checkBody
    , commentExitCode
    , compareComment
    , describeCommentError
    , planComment
    , postComment
    , renderCommentOutcome
    )
import LarpTools.Comment qualified as CI (CommentInput (..))
import LarpTools.Fake
    ( FakeCall (..)
    , World (..)
    , WriteQuirk (..)
    , emptyWorld
    , runCommentWritesFake
    , runFake
    , runIssuesFake
    , runLogCollect
    , runReviewsFake
    , runServerFake
    )
import LarpTools.Fixture (Recorded (..), jsonReply, testClient, testToken, withFixture)
import LarpTools.Forge.Effect.CommentWrites (runCommentWritesHttp)
import LarpTools.Forge.Effect.Issues (runIssuesHttp)
import LarpTools.Forge.Effect.Reviews (runReviewsHttp)
import LarpTools.Forge.Effect.Server (runServerHttp)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Issue (CommentId (..), IssueComment (..), Thread (..), ThreadKind (..), ThreadState (..))
import LarpTools.Forge.Issue qualified as IC (IssueComment (..))
import LarpTools.Forge.Pull (PrState (..))
import LarpTools.Forge.Review (PostedLine (..), Review (..), ReviewId (..), ReviewState (..))
import LarpTools.Forge.Types (ForgeNumber (..), Login (..), RepoRef, apiPath)
import LarpTools.Forge.WriteFailure (WriteFailure (..))
import LarpTools.Replies (commentReply, created, listing, missing, ok, threadReply)
import LarpTools.Review.Privacy (Term, mkTerm)


tests :: TestTree
tests =
    testGroup
        "Comment"
        [ pureTests
        , scenarios
        , throughTheServer
        ]


pureTests :: TestTree
pureTests =
    testGroup
        "pure"
        [ testCase "the body: wrapped lines exit 2, a privacy term exits 4; a clean body passes" $ do
            assertLeft (checkBody testTerms "a wrapped\nline\n") >>= (@?= 2) . commentExitCode
            err <- assertLeft $ checkBody testTerms "see ~/Private/x\n"
            commentExitCode err @?= 4
            assertContains "body line 1: see ~/Private/x" $ describeCommentError err
            assertRight $ checkBody testTerms "@author-b thanks, fixed in the last push.\n"
        , testCase "plan: a locked thread is refused; others' newer activity too, unless --seen-after covers it" $ do
            plan <- assertRight $ planComment input facts
            plan @?= CommentPlan {repo = upstreamRepo, number = n12, body = input.body, author = Login "me"}
            assertLeft (planComment input facts {thread = (issueThread 12) {locked = True}}) >>= (@?= ThreadLocked)
            let newer = facts {comments = [issueComment 1 "bob" "new" (utc 10 5)]}
            assertLeft (planComment input newer) >>= (@?= 7) . commentExitCode
            _ <- assertRight $ planComment input {seenAfter = Just $ utc 10 5} newer
            _ <- assertRight $ planComment input facts {comments = [issueComment 2 "me" "ours" (utc 10 5)]}
            pure ()
        , testCase "read-back: ours with the body passes; another author or body is named" $ do
            let plan = CommentPlan {repo = upstreamRepo, number = n12, body = "Fixed.\n", author = Login "me"}
                stored = issueComment 9 "me" "Fixed.\r\n" (utc 11 0)
            compareComment plan stored @?= []
            compareComment plan stored {IC.author = Login "x"} @?= [AuthorDiffers (Login "x")]
            compareComment plan stored {IC.body = "Fixed!"} @?= [BodyDiffers "Fixed!"]
        , testCase "exit codes" $ do
            let failure = ServerError (apiPath []) 502
            map
                commentExitCode
                [ ThreadUnreadable failure
                , ThreadLocked
                , ActivityUnreadable failure
                , WriteFailed $ NotPermitted $ Forbidden (apiPath []) "no"
                , WriteFailed $ MaybeWritten failure
                , ReadBackUnreadable (CommentId 1) failure
                , ReadBackMismatch (CommentId 1) []
                ]
                @?= [1, 3, 7, 3, 5, 5, 5]
        ]
  where
    facts = CommentFacts {thread = issueThread 12, me = Login "me", comments = [], reviews = [], lineComments = []}


scenarios :: TestTree
scenarios =
    testGroup
        "on the fake forge"
        [ testCase "an issue: posted, read back by id, printed with its link" $ do
            (result, world, calls) <- run okWorld input
            outcome <- assertRight result
            renderCommentOutcome outcome @?= "COMMENT 501 https://forge.test/ic/501\n"
            [(n, b) | CreatedComment n b <- calls] @?= [(n12, input.body)]
            [() | GotIssueComment (CommentId 501) <- calls] @?= [()]
            [() | ListedReviews _ <- calls] @?= []
            map (.body) (Map.findWithDefault [] (upstreamRepo, n12) world.issueComments) @?= [input.body]
        , testCase "a pull request: its reviews and others' diff-line comments count as activity" $ do
            let world =
                    okWorld
                        { threads = Map.fromList [(upstreamRepo, [(issueThread 12) {kind = PullThread}])]
                        , pulls = Map.fromList [(upstreamRepo, [pull 12 "author-b" Open (fullSha "abcdef12") True])]
                        , reviews = Map.fromList [((upstreamRepo, n12), [(reviewBy 3 "dave" Commented Nothing (utc 9 0)) {codeComments = 1}])]
                        , reviewComments =
                            Map.fromList [((upstreamRepo, n12, ReviewId 3), [lineComment 1 3 "dave" "a.rs" (OnNewLine 1) 0 "inline" (utc 10 1)])]
                        }
            (result, _, calls) <- run world input
            err <- assertLeft result
            commentExitCode err @?= 7
            assertContains "dave 2026-12-08T10:01:00Z" $ describeCommentError err
            writes calls @?= 0
            -- Control: read up to it, then it posts.
            (seen, _, _) <- run world input {seenAfter = Just $ utc 10 1}
            _ <- assertRight seen
            pure ()
        , testCase "a locked thread: refused, nothing posted" $ do
            (result, _, calls) <- run okWorld {threads = Map.fromList [(upstreamRepo, [(issueThread 12) {locked = True}])]} input
            assertLeft result >>= (@?= ThreadLocked)
            writes calls @?= 0
        , testCase "privacy or a wrapped body: refused before any request" $
            mapM_
                ( \(body, code) -> do
                    (result, _, calls) <- run okWorld input {CI.body = body}
                    assertLeft result >>= (@?= code) . commentExitCode
                    calls @?= []
                )
                [("see ~/Private/x\n", 4), ("a wrapped\nbody\n", 2)]
        , testCase "activity that cannot be read: refused, exit 7" $ do
            let failing = okWorld {failOn = \case ListedIssueComments _ -> Just $ ServerError (apiPath ["comments"]) 502; _ -> Nothing}
            (result, _, calls) <- run failing input
            assertLeft result >>= (@?= 7) . commentExitCode
            writes calls @?= 0
        , testCase "stored with another body: posted and wrong, exit 5" $ do
            (result, _, _) <- run okWorld {quirks = [StoreCommentBodyAs "something older"]} input
            err <- assertLeft result
            err @?= ReadBackMismatch (CommentId 501) [BodyDiffers "something older"]
            commentExitCode err @?= 5
            assertContains "IS POSTED" $ describeCommentError err
        , testCase "the forge refusing: 403 not permitted, exit 3; no clear answer, exit 5" $ do
            let refuse failure = okWorld {failOn = \case CreatedComment {} -> Just failure; _ -> Nothing}
            (r403, _, _) <- run (refuse $ Forbidden (apiPath ["comments"]) "You cannot change a locked issue.") input
            e403 <- assertLeft r403
            commentExitCode e403 @?= 3
            assertContains "not permitted for this account" $ describeCommentError e403
            (r502, _, _) <- run (refuse $ ServerError (apiPath ["comments"]) 502) input
            assertLeft r502 >>= (@?= 5) . commentExitCode
        , testCase "a dry run checks everything and posts nothing" $ do
            (result, _, calls) <- run okWorld input {dryRun = True}
            outcome <- assertRight result
            writes calls @?= 0
            case outcome of
                WouldComment plan -> plan.body @?= input.body
                other -> assertFailure $ show other
            assertContains "POST /repos/upstream/game/issues/12/comments" $ renderCommentOutcome outcome
        ]


throughTheServer :: TestTree
throughTheServer =
    testGroup
        "through the server"
        [ testCase "the POST's payload, then the read-back by id" $ do
            store <- newTVarIO []
            withFixture (server store Nothing) $ \port seen -> do
                client <- testClient port (Just testToken)
                (result, _) <- runEff $ runLogCollect $ http client $ postComment input
                outcome <- assertRight result
                renderCommentOutcome outcome @?= "COMMENT 501 https://forge.test/ic/501\n"
                requests <- seen
                [(r.path, Aeson.eitherDecode r.body) | r <- requests, r.method == "POST"]
                    @?= [(issuePath <> ["comments"], Right $ Aeson.object ["body" Aeson..= input.body])]
                [r.path | r <- requests, r.method == "GET", r.path == take 5 issuePath <> ["issues", "comments", "501"]]
                    @?= [take 5 issuePath <> ["issues", "comments", "501"]]
        , testCase "a 403 is not permitted for this account; a 503 is not retried" $
            mapM_
                ( \(reply, code) -> do
                    store <- newTVarIO []
                    withFixture (server store $ Just reply) $ \port seen -> do
                        client <- testClient port (Just testToken)
                        (result, _) <- runEff $ runLogCollect $ http client $ postComment input
                        assertLeft result >>= (@?= code) . commentExitCode
                        requests <- seen
                        length [() | r <- requests, r.method == "POST"] @?= 1
                )
                [ (jsonReply status403 [] "{\"message\":\"You cannot change a locked issue.\"}", 3)
                , (jsonReply status503 [] "{}", 5)
                ]
        ]
  where
    http client = runServerHttp client . runIssuesHttp client . runReviewsHttp client . runCommentWritesHttp client


-- | A local forge with issue 12, read by @me@; comments live in the
-- store; a POST fails with the given reply when there is one.
server :: TVar [IssueComment] -> Maybe Response -> Recorded -> IO Response
server store failPosts r = case (r.method, drop 2 r.path) of
    ("GET", ["user"]) -> pure $ ok $ Aeson.object ["login" Aeson..= ("me" :: Text)]
    ("GET", ["repos", "upstream", "game", "issues", "12"]) -> pure $ ok $ threadReply $ issueThread 12
    ("GET", ["repos", "upstream", "game", "issues", "12", "comments"]) -> listing . map commentReply <$> readTVarIO store
    ("GET", ["repos", "upstream", "game", "issues", "comments", cid]) ->
        maybe missing (ok . commentReply) . lookupComment cid <$> readTVarIO store
    ("POST", _) | Just reply <- failPosts -> pure reply
    ("POST", ["repos", "upstream", "game", "issues", "12", "comments"]) -> case Aeson.eitherDecode r.body of
        Right (Aeson.Object o) | Just (Aeson.String body) <- KeyMap.lookup "body" o -> do
            let new = issueComment 501 "me" (T.replace "\n" "\r\n" body) (utc 11 0)
            atomically $ modifyTVar' store (<> [new])
            pure $ created $ commentReply new
        _ -> pure missing
    _ -> pure missing
  where
    lookupComment cid = foldr (\c acc -> if T.pack (show c.commentId.unCommentId) == cid then Just c else acc) Nothing


-- | Run @comment@ on the fakes.
run :: World -> CommentInput -> IO (Either CommentError CommentOutcome, World, [FakeCall])
run world i = do
    let ran@(result, _, _) =
            runPureEff $
                runFake world $
                    runServerFake $
                        runIssuesFake $
                            runReviewsFake $
                                runCommentWritesFake $
                                    postComment i
    assertPrintsAscii describeCommentError renderCommentOutcome result
    pure ran


writes :: [FakeCall] -> Int
writes calls = length [() | CreatedComment {} <- calls]


-- | Issue 12 by @author-b@, open, unlocked; we are @me@.
okWorld :: World
okWorld = emptyWorld {user = Right $ Login "me", threads = Map.fromList [(upstreamRepo, [issueThread 12])]}


issueThread :: Int -> Thread
issueThread n = Build.thread (fromIntegral n) "author-b" IssueThread ThreadOpen (utc 9 0)


-- | A reply on issue 12, its body written at 10:00.
input :: CommentInput
input =
    CommentInput
        { repo = upstreamRepo
        , number = n12
        , body = "@author-b thanks: fixed in the last push.\n\nThe test covers both paths now.\n"
        , bodyWrittenAt = utc 10 0
        , seenAfter = Nothing
        , terms = testTerms
        , dryRun = False
        }


n12 :: ForgeNumber
n12 = ForgeNumber 12


issuePath :: [Text]
issuePath = ["api", "v1", "repos", "upstream", "game", "issues", "12"]


testTerms :: [Term]
testTerms = map (either (error . T.unpack) id . mkTerm) ["Private/", "Codename"]


-- | The repository tests use as upstream.
upstreamRepo :: RepoRef
upstreamRepo = Build.upstream
