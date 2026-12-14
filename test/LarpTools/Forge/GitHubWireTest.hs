{- | Decoding GitHub's replies (recorded from public reads on GitHub and
made neutral, in @test/fixtures/github/@) and encoding what the tool
sends it: each decoder on its fixture, each refusal beside an edited
copy of the fixture that passes (the positive control).
-}
module LarpTools.Forge.GitHubWireTest
    ( tests
    ) where

import Control.Monad (void, (>=>))
import Data.Aeson (Value, eitherDecode, object, (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Fixture (fixtureFile)
import LarpTools.Forge.Issue (Thread (..), ThreadKind (..), ThreadState (..))
import LarpTools.Forge.Pull
    ( BranchHead (..)
    , Head (..)
    , MergeState (..)
    , MergeStatus (..)
    , NewPull (..)
    , PrState (..)
    , PullRequest (..)
    , Readiness (..)
    , ReviewDecision (..)
    , mergeStatusName
    , parseMergeStatus
    , parseReviewDecision
    , reviewDecisionName
    )
import LarpTools.Forge.Release (Asset (..), AssetName (..), Channel (..), NewRelease (..), Publication (..), Release (..))
import LarpTools.Forge.Review
    ( InlineComment (..)
    , NewReview (..)
    , PostedLine (..)
    , Review (..)
    , ReviewComment (..)
    , ReviewCommentId (..)
    , ReviewEvent (..)
    , ReviewId (..)
    , ReviewState (..)
    )
import LarpTools.Forge.Timeline (Push (..), TimelineEntry (..), TimelineEvent (..), TimelineId (..))
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , Login (..)
    , Owner (..)
    , RepoName (..)
    , RepoRef (..)
    , ServerVersion (..)
    , Sha
    , Tag (..)
    , mkSha
    , renderSha
    )
import LarpTools.Forge.Wire (decodeIssueComment, decodeLogin)
import LarpTools.Forge.Wire.GitHub
    ( TagTarget (..)
    , decodeBranchCommit
    , decodePull
    , decodeReadiness
    , decodeReadyAnswer
    , decodeRelease
    , decodeReview
    , decodeReviewComment
    , decodeReviewCommentCount
    , decodeReviewCommentOf
    , decodeSearchNumber
    , decodeTagObject
    , decodeTagRef
    , decodeThread
    , decodeTimelineEntry
    , decodeVersions
    , encodeDismissal
    , encodeNewPull
    , encodeNewRelease
    , encodeNewReview
    , encodeSubmission
    , eventWire
    , joinMergeCloses
    , readinessQuery
    , readyMutation
    )
import LarpTools.Review.Diff (CommentTarget (..), Side (..), locate, parsePrDiff)

import LarpTools.Forge.Wire qualified as Forgejo


tests :: TestTree
tests =
    testGroup
        "GitHub wire"
        [ pulls
        , reviews
        , threads
        , timeline
        , releasesAndRefs
        , encoders
        ]


pulls :: TestTree
pulls =
    testGroup
        "pulls"
        [ testCase "a merged pull request: merged_at set, mergeable null (still computing), its head's fork" $ do
            pull <- decodeFile "pull.json" decodePull
            pull.number @?= ForgeNumber 5714
            pull.state @?= Merged
            pull.mergeable @?= MergeNotComputed
            (pull.locked, pull.draft) @?= (False, False)
            pull.head @?= FromBranch BranchHead {repo = RepoRef (Owner "user-a") (RepoName "game"), branch = BranchName "feature-1", sha = commitId "ba0e233872d5c440a46adf9f0725aa5c057e5a44"}
            pull.headLabel @?= "user-a:feature-1"
            pull.baseRef @?= BranchName "main"
            length pull.requestedReviewers @?= 10
            pull.url @?= "https://github.test/upstream/game/pull/5714"
        , testCase "an open one mergeable, a draft flagged" $ do
            open <- decodeFile "pull-open.json" decodePull
            (open.state, open.mergeable, open.author) @?= (Open, MergesCleanly, Login "fork-owner")
            draft <- decodeFile "pull-draft.json" decodePull
            draft.draft @?= True
            conflicted <- editFile "pull-open.json" [] $ KeyMap.insert "mergeable" (Aeson.Bool False)
            assertRight (parseEither decodePull conflicted) >>= (@?= HasConflicts) . (.mergeable)
        , testCase "a listing's simpler shape (no merged, no mergeable): merged by merged_at" $ do
            listed <- decodeFile "pulls.json" $ arrayOf decodePull
            map (\p -> (p.number, p.state, p.mergeable)) listed
                @?= [(ForgeNumber 5821, Open, MergeNotComputed), (ForgeNumber 5811, Merged, MergeNotComputed)]
        , testCase "open and merged at once is refused; a deleted head repository is HeadRepoGone" $ do
            bad <- editFile "pull-open.json" [] $ KeyMap.insert "merged_at" (Aeson.String "2026-12-10T00:00:00Z")
            failsNaming "open and merged" decodePull bad
            gone <- editFile "pull-open.json" ["head"] $ KeyMap.insert "repo" Aeson.Null
            assertRight (parseEither decodePull gone) >>= \p -> case p.head of
                HeadRepoGone (BranchName "feature-2") _ -> pure ()
                other -> assertFailure $ "expected HeadRepoGone, got " <> show other
        , testCase "a search item's number" $ do
            numbers <- decodeFile "search-issues.json" $ Aeson.withObject "search" $ \o -> o Aeson..: "items" >>= arrayOf decodeSearchNumber
            numbers @?= [ForgeNumber 5811]
        ]


reviews :: TestTree
reviews =
    testGroup
        "reviews"
        [ testCase "reviews: states, commit, time, the count the interpreter gives, no stale mark" $ do
            let counts (ReviewId 6286575993) = 2
                counts _ = 0
            got <- decodeFile "reviews.json" $ arrayOf (decodeReview counts)
            map (.state) got @?= [Commented, Approved, Commented]
            map (.codeComments) got @?= [0, 2, 0]
            map (.stale) got @?= [False, False, False]
            map (.dismissed) got @?= [False, False, False]
            fmap renderSha (head' got >>= (.commit)) @?= Just "ba0e233872d5c440a46adf9f0725aa5c057e5a44"
            (head' got >>= (.submittedAt)) @?= Just (UTCTime (fromGregorian 2026 12 10) (19 * 3600 + 9 * 60 + 59))
        , testCase "DISMISSED is a dismissed verdict; PENDING has no time; an unknown state fails by name" $ do
            dismissed <- editFile "reviews.json" [] id >>= firstOf (KeyMap.insert "state" (Aeson.String "DISMISSED"))
            r <- assertRight $ parseEither (decodeReview (const 0)) dismissed
            (r.state, r.dismissed) @?= (DismissedVerdict, True)
            pending <- editFile "reviews.json" [] id >>= firstOf (KeyMap.insert "state" (Aeson.String "PENDING") . KeyMap.delete "submitted_at")
            p <- assertRight $ parseEither (decodeReview (const 0)) pending
            (p.state, p.submittedAt) @?= (PendingReview, Nothing)
            odd' <- editFile "reviews.json" [] id >>= firstOf (KeyMap.insert "state" (Aeson.String "APPROVE"))
            failsNaming "\"APPROVE\"" (decodeReview (const 0)) odd'
        , testCase "diff-line comments: a range from start_line, one line, an outdated one at original_line" $ do
            got <- decodeFile "review-comments.json" $ arrayOf decodeReviewComment
            map (\c -> (c.line, c.extraLines)) got @?= [(OnNewLine 8103, 32), (OnNewLine 742, 0), (OnNewLine 4915, 0)]
            map (.review) got @?= map ReviewId [6276429360, 6291643179, 6291397251]
            map (.author) (take 1 got) @?= [Login "user-o"]
        , testCase "a LEFT comment is on the old file; a file comment has no line; no line at all fails" $ do
            left <- editFile "review-comments.json" [] id >>= firstOf (KeyMap.insert "side" "LEFT" . KeyMap.insert "start_side" "LEFT")
            c <- assertRight $ parseEither decodeReviewComment left
            (c.line, c.extraLines) @?= (OnOldLine 8103, 32)
            file <- editFile "review-comments.json" [] id >>= firstOf (KeyMap.insert "subject_type" "file" . KeyMap.insert "line" Aeson.Null . KeyMap.insert "original_line" Aeson.Null)
            f <- assertRight $ parseEither decodeReviewComment file
            f.line @?= OnFile
            nowhere <- editFile "review-comments.json" [] id >>= firstOf (KeyMap.insert "line" Aeson.Null . KeyMap.insert "original_line" Aeson.Null)
            n <- assertRight $ parseEither decodeReviewComment nowhere
            (n.line, n.extraLines) @?= (OnUnknownLine, 0)
        , testCase "the per-review reply names no line or side: an unknown line, not a failure" $ do
            got <- decodeFile "review-comments-legacy.json" $ arrayOf decodeReviewComment
            map (\c -> (c.commentId, c.review, c.line)) got @?= [(ReviewCommentId 4890280013, ReviewId 6301963162, OnUnknownLine)]
        , testCase "a review's comments from the pull request's listing: its own read whole, others' skipped unread" $ do
            got <- decodeFile "pull-comments.json" $ arrayOf (decodeReviewCommentOf $ ReviewId 6301963162)
            map (fmap (\c -> (c.commentId, c.line))) got @?= replicate 5 Nothing <> [Just (ReviewCommentId 4890280013, OnNewLine 1031), Nothing]
            outdated <- decodeFile "pull-comments.json" $ arrayOf (decodeReviewCommentOf $ ReviewId 6265035846)
            map (\c -> (c.line, c.extraLines)) (catMaybes outdated) @?= zip (map OnNewLine [538, 1087, 571, 580, 1145]) [1, 0, 0, 0, 0]
            -- an odd comment of another review cannot fail the listing; the same in this review fails by name
            odd' <- editFile "pull-comments.json" [] id >>= firstOf (KeyMap.insert "side" "UP" . KeyMap.insert "start_side" "UP")
            (void <$> parseEither (decodeReviewCommentOf $ ReviewId 6301963162) odd') @?= Right Nothing
            failsNaming "side: unknown value" (decodeReviewCommentOf $ ReviewId 6265035846) odd'
            noReview <- editFile "pull-comments.json" [] id >>= firstOf (KeyMap.insert "pull_request_review_id" Aeson.Null)
            (void <$> parseEither (decodeReviewCommentOf $ ReviewId 6265035846) noReview) @?= Right Nothing
        , testCase "a comment counts toward its review" $ do
            owners <- decodeFile "review-comments.json" $ arrayOf decodeReviewCommentCount
            owners @?= map (Just . ReviewId) [6276429360, 6291643179, 6291397251]
        ]


threads :: TestTree
threads =
    testGroup
        "threads"
        [ testCase "an issue: locked, its state and kind; a search item with pull_request is a pull request" $ do
            issue <- decodeFile "issue.json" decodeThread
            (issue.number, issue.kind, issue.state, issue.locked, issue.author) @?= (ForgeNumber 5831, IssueThread, ThreadOpen, False, Login "user-q")
            listed <- decodeFile "issues.json" $ arrayOf decodeThread
            map (.number) listed @?= [ForgeNumber 5832, ForgeNumber 5831]
            [item] <- decodeFile "search-issues.json" $ Aeson.withObject "search" $ \o -> o Aeson..: "items" >>= arrayOf decodeThread
            (item.kind, item.state) @?= (PullThread, ThreadClosed)
        , testCase "issue comments and users share Forgejo's shapes" $ do
            comments <- decodeFile "issue-comments.json" $ arrayOf decodeIssueComment
            length comments @?= 2
            decodeFile "user.json" decodeLogin >>= (@?= Login "fork-owner")
        ]


timeline :: TestTree
timeline =
    testGroup
        "timeline"
        [ testCase "the events acted on decode; every other one (documented or not) is left out" $ do
            entries <- catMaybes <$> decodeFile "timeline.json" (arrayOf decodeTimelineEntry)
            map (\e -> (e.entryId, kindOf e.event, e.actor)) entries
                @?= [ (TimelineId 38932383385, "closed", Just $ Login "user-l")
                    , (TimelineId 7597466436, "comment", Just $ Login "user-s")
                    , (TimelineId 38929083792, "push", Just $ Login "user-v")
                    , (TimelineId 38932383107, "merged", Just $ Login "user-l")
                    , (TimelineId 6286472854, "review", Just $ Login "user-l")
                    ]
            [p | HeadPushed p <- map (.event) entries] @?= [Push {forced = True, commits = [commitId "c29b88b56dd3caa7762cf92242ecf1c43083baae"]}]
            [r | ReviewSubmitted r <- map (.event) entries] @?= [ReviewId 6286472854]
        , testCase "a merge's own close (same time, same person) joins the merge; another close stays" $ do
            entries <- catMaybes <$> decodeFile "timeline.json" (arrayOf decodeTimelineEntry)
            map (kindOf . (.event)) (joinMergeCloses entries) @?= ["comment", "push", "merged", "review"]
            let later = [TimelineEntry {entryId = e.entryId, actor = e.actor, at = UTCTime (fromGregorian 2026 12 12) 0, url = e.url, event = e.event} | e <- entries, e.event == StateClosed]
            map (kindOf . (.event)) (joinMergeCloses $ entries <> later) @?= ["comment", "push", "merged", "review", "closed"]
        , testCase "an acted-on event without its id fails by field" $ do
            value <- editFile "timeline.json" [] id
            noId <- case value of
                Aeson.Array items -> case [o | Aeson.Object o <- toList items, KeyMap.lookup "event" o == Just "commented"] of
                    o : _ -> pure $ Aeson.Object $ KeyMap.delete "id" o
                    [] -> assertFailure "no commented entry"
                _ -> assertFailure "not an array"
            failsNaming "id" decodeTimelineEntry noId
        ]
  where
    kindOf :: TimelineEvent -> Text
    kindOf = \case
        CommentAdded _ -> "comment"
        ReviewSubmitted _ -> "review"
        HeadPushed _ -> "push"
        StateClosed -> "closed"
        StateReopened -> "reopened"
        StateMerged -> "merged"
        OtherEvent _ -> "other"


releasesAndRefs :: TestTree
releasesAndRefs =
    testGroup
        "releases and refs"
        [ testCase "a test build's release: a published pre-release on its branch, with its zip" $ do
            release <- decodeFile "release-test.json" decodeRelease
            (release.tag, release.target, release.publication, release.channel) @?= (Tag "test-view-age-a7fa4839", "feature-5", Published, PreRelease)
            release.author @?= Login "fork-owner"
            map (\a -> (a.name.unAssetName, a.size)) release.assets @?= [("game-v1.3.1-linux-rc.3-test-view-age-a7fa48393950-UPDATE.zip", 18753122)]
            map (.download) release.assets
                @?= ["https://github.test/fork-owner/game/releases/download/test-view-age-a7fa4839/game-v1.3.1-linux-rc.3-test-view-age-a7fa48393950-UPDATE.zip"]
        , testCase "a null name and body read as empty; a missing author fails" $ do
            nulls <- editFile "release.json" [] $ KeyMap.insert "name" Aeson.Null . KeyMap.insert "body" Aeson.Null
            r <- assertRight $ parseEither decodeRelease nulls
            (r.title, r.body) @?= ("", "")
            noAuthor <- editFile "release.json" [] $ KeyMap.delete "author"
            failsNaming "author" decodeRelease noAuthor
        , testCase "a lightweight tag names its commit; an annotated one its tag object, peeled next" $ do
            decodeFile "tag-ref.json" decodeTagRef >>= (@?= TagCommit (commitId "722913d3a84a795654a0d8986c37a24dcd890801"))
            annotated <- editFile "tag-ref.json" ["object"] $ KeyMap.insert "type" "tag"
            assertRight (parseEither decodeTagRef annotated) >>= (@?= TagObject (commitId "722913d3a84a795654a0d8986c37a24dcd890801"))
            assertRight (parseEither decodeTagObject annotated) >>= (@?= TagObject (commitId "722913d3a84a795654a0d8986c37a24dcd890801"))
            tree <- editFile "tag-ref.json" ["object"] $ KeyMap.insert "type" "tree"
            failsNaming "not a commit" decodeTagRef tree
        , testCase "a branch's tip is its commit.sha; the API versions stand for the server's" $ do
            decodeFile "branch.json" decodeBranchCommit >>= (@?= commitId "0892dc2e1f08e39cccb1cf9d0efb20a7cf2f5543")
            decodeFile "versions.json" decodeVersions >>= (@?= ServerVersion "GitHub REST API 2026-03-10, 2022-11-28")
        ]


encoders :: TestTree
encoders =
    testGroup
        "encoders"
        [ testCase "a pending review: no event; each comment on its line and side, a range from start_line" $ do
            diff <- assertRight $ parsePrDiff aSha "diff --git a/f b/f\n--- a/f\n+++ b/f\n@@ -1,3 +1,3 @@\n a\n-b\n+c\n d\n"
            range <- assertRight $ locate diff $ CommentTarget "f" NewSide 3 (Just 2)
            old <- assertRight $ locate diff $ CommentTarget "f" OldSide 2 Nothing
            encodeNewReview NewReview {commit = aSha, body = "b", comments = [InlineComment range "n", InlineComment old "o"]}
                @?= object
                    [ "commit_id" .= renderSha aSha
                    , "body" .= ("b" :: Text)
                    , "comments"
                        .= [ object ["path" .= ("f" :: Text), "body" .= ("n" :: Text), "line" .= (3 :: Int), "side" .= ("RIGHT" :: Text), "start_line" .= (2 :: Int), "start_side" .= ("RIGHT" :: Text)]
                           , object ["path" .= ("f" :: Text), "body" .= ("o" :: Text), "line" .= (2 :: Int), "side" .= ("LEFT" :: Text)]
                           ]
                    ]
        , testCase "submitting: GitHub's event names, not Forgejo's" $ do
            map eventWire [Approve, RequestChanges, Comment] @?= ["APPROVE", "REQUEST_CHANGES", "COMMENT"]
            map Forgejo.eventWire [Approve, RequestChanges, Comment] @?= ["APPROVED", "REQUEST_CHANGES", "COMMENT"]
            encodeSubmission Approve "ok" @?= object ["event" .= ("APPROVE" :: Text), "body" .= ("ok" :: Text)]
        , testCase "a dismissal: the message and event DISMISS" $
            encodeDismissal "m" @?= object ["message" .= ("m" :: Text), "event" .= ("DISMISS" :: Text)]
        , testCase "a new pull request: the draft flag, the title as given" $ do
            let new d = NewPull {headOwner = Login "me", headBranch = BranchName "topic", base = BranchName "main", title = "T", body = "B", draft = d}
            encodeNewPull (new True)
                @?= object ["head" .= ("me:topic" :: Text), "base" .= ("main" :: Text), "title" .= ("T" :: Text), "body" .= ("B" :: Text), "draft" .= True]
            encodeNewPull (new False)
                @?= object ["head" .= ("me:topic" :: Text), "base" .= ("main" :: Text), "title" .= ("T" :: Text), "body" .= ("B" :: Text), "draft" .= False]
        , testCase "a new release: a pre-release is never made Latest; a release always is" $ do
            let new c = NewRelease {tag = Tag "t", target = BranchName "b", title = "T", body = "B", channel = c}
                field k v = case v of
                    Aeson.Object o -> KeyMap.lookup k o
                    _ -> Nothing
            (field "prerelease" (encodeNewRelease $ new PreRelease), field "make_latest" (encodeNewRelease $ new PreRelease))
                @?= (Just (Aeson.Bool True), Just "false")
            (field "prerelease" (encodeNewRelease $ new Stable), field "make_latest" (encodeNewRelease $ new Stable))
                @?= (Just (Aeson.Bool False), Just "true")
        , testCase "readiness: an aliased pullRequest per number; null is no decision, UNKNOWN no status" $ do
            let query = readinessQuery [ForgeNumber 5, ForgeNumber 7]
            assertContains "repository(owner: $owner, name: $name)" query
            assertContains "p5: pullRequest(number: 5) { reviewDecision mergeStateStatus }" query
            assertContains "p7: pullRequest(number: 7) { reviewDecision mergeStateStatus }" query
            -- The answer's data, as postGraphQL hands it on.
            readiness <- decodeFile "readiness.json" $ Aeson.withObject "answer" (Aeson..: "data") >=> decodeReadiness (map ForgeNumber [5, 7, 9])
            readiness
                @?= Map.fromList
                    [ (ForgeNumber 5, Readiness (Just ReviewRequired) (Just StatusBlocked))
                    , (ForgeNumber 7, Readiness Nothing Nothing)
                    , (ForgeNumber 9, Readiness (Just ReviewApproved) (Just StatusClean))
                    ]
            let one d st = object ["repository" .= object ["p1" .= object ["reviewDecision" .= d, "mergeStateStatus" .= st]]]
            assertLeft (parseEither (decodeReadiness [ForgeNumber 1]) $ one (Just "MAYBE" :: Maybe Text) ("CLEAN" :: Text)) >>= assertContains "MAYBE" . T.pack
            assertLeft (parseEither (decodeReadiness [ForgeNumber 1]) $ one (Nothing :: Maybe Text) ("SOON" :: Text)) >>= assertContains "SOON" . T.pack
            parseEither (decodeReadiness [ForgeNumber 1]) (one (Just "CHANGES_REQUESTED" :: Maybe Text) ("HAS_HOOKS" :: Text))
                @?= Right (Map.fromList [(ForgeNumber 1, Readiness (Just ReviewChangesRequested) (Just StatusHasHooks))])
            [m | m <- [minBound .. maxBound], parseMergeStatus (mergeStatusName m) /= Just m] @?= []
            [d | d <- [minBound .. maxBound], parseReviewDecision (reviewDecisionName d) /= Just d] @?= []
        , testCase "ready: the smallest mutation, and its answer's draft flag" $ do
            assertContains "markPullRequestReadyForReview(input: {pullRequestId: $id})" readyMutation
            assertContains "isDraft" readyMutation
            let answer d = object ["markPullRequestReadyForReview" .= object ["pullRequest" .= object ["isDraft" .= d]]]
            parseEither decodeReadyAnswer (answer False) @?= Right False
            parseEither decodeReadyAnswer (answer True) @?= Right True
        ]
  where
    aSha = commitId "1111111111111111111111111111111111111111"


commitId :: Text -> Sha
commitId = either (error . T.unpack) id . mkSha


head' :: [a] -> Maybe a
head' = \case
    x : _ -> Just x
    [] -> Nothing


arrayOf :: (Value -> Parser a) -> Value -> Parser [a]
arrayOf decode = Aeson.withArray "array" $ traverse decode . toList


-- | A fixture under @github/@, decoded.
decodeFile :: FilePath -> (Value -> Parser a) -> IO a
decodeFile name decode = do
    value <- assertRight . eitherDecode =<< fixtureFile ("github/" <> name)
    assertRight $ parseEither decode value


-- | A fixture under @github/@ with one object inside it (at the key path)
-- changed.
editFile :: FilePath -> [Aeson.Key] -> (Aeson.Object -> Aeson.Object) -> IO Value
editFile name keys change = do
    value <- assertRight . eitherDecode =<< fixtureFile ("github/" <> name)
    pure $ go keys value
  where
    go [] (Aeson.Object o) = Aeson.Object $ change o
    go (k : rest) (Aeson.Object o) = Aeson.Object $ maybe o (\v -> KeyMap.insert k (go rest v) o) $ KeyMap.lookup k o
    go _ other = other


-- | An array fixture's first object, changed.
firstOf :: (Aeson.Object -> Aeson.Object) -> Value -> IO Value
firstOf change = \case
    Aeson.Array items -> case toList items of
        Aeson.Object o : _ -> pure $ Aeson.Object $ change o
        _ -> assertFailure "the first entry is not an object"
    _ -> assertFailure "not an array"


-- | The decoder fails, naming the fragment.
failsNaming :: (Show a) => String -> (Value -> Parser a) -> Value -> IO ()
failsNaming fragment decode value = do
    err <- assertLeft $ parseEither decode value
    if fragment `isInfixOf` err
        then pure ()
        else assertFailure $ "expected " <> show fragment <> " in " <> show err
