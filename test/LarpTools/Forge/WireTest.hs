{- | Decoding the forge's JSON: the fixtures (shaped like real replies, with
fields the tool ignores) decode to the expected values, and every
impossible or unknown value fails with the field named.
-}
module LarpTools.Forge.WireTest
    ( tests
    ) where

import Data.Aeson (Value, eitherDecode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import Data.Foldable (toList)
import Data.List (isInfixOf)
import Data.Text (Text)
import Hedgehog (forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Aeson qualified as Aeson
import Hedgehog.Gen qualified as Gen

import LarpTools.Assert (assertLeft, assertRight)
import LarpTools.Fixture (fixtureFile)
import LarpTools.Forge.Issue (IssueComment (..), Thread (..), ThreadKind (..), ThreadState (..))
import LarpTools.Forge.Pull (BranchHead (..), Head (..), MergeState (..), NewPull (..), PrState (..), PullRequest (..))
import LarpTools.Forge.Release (Asset (..), AssetId (..), AssetName (..), Channel (..), NewRelease (..), Publication (..), Release (..), ReleaseEdit (..), ReleaseId (..))
import LarpTools.Forge.Review
    ( InlineComment (..)
    , NewReview (..)
    , PostedLine (..)
    , Review (..)
    , ReviewComment (..)
    , ReviewEvent (..)
    , ReviewId (..)
    , ReviewState (..)
    , Reviewer (..)
    , eventState
    )
import LarpTools.Forge.Timeline (OtherKind (..), Push (..), TimelineEntry (..), TimelineEvent (..))
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , LabelName (..)
    , Login (..)
    , Owner (..)
    , RepoName (..)
    , RepoRef (..)
    , Sha
    , Tag (..)
    , TeamName (..)
    , mkSha
    , renderSha
    )
import LarpTools.Forge.Wire
    ( decodeBranchCommit
    , decodeIssueComment
    , decodePull
    , decodeRelease
    , decodeReview
    , decodeReviewComment
    , decodeTagCommit
    , decodeThread
    , decodeTimelineEntry
    , encodeDismissal
    , encodeNewComment
    , encodeNewPull
    , encodeNewRelease
    , encodeNewReview
    , encodeReleaseEdit
    , encodeReviewRequest
    , encodeSubmission
    , encodeTitleEdit
    , eventWire
    )
import LarpTools.Review.Diff (CommentTarget (..), Side (..), locate, parsePrDiff)


tests :: TestTree
tests =
    testGroup
        "Wire"
        [ testCase "a pull request from a branch" $ do
            pull <- decodeFile "pull-branch.json" decodePull
            pull.number @?= ForgeNumber 12
            pull.author @?= Login "author-a"
            pull.state @?= Open
            pull.baseRef @?= BranchName "main"
            (pull.locked, pull.mergeable) @?= (False, MergesCleanly)
            pull.requestedReviewers @?= [Login "reviewer-b"]
            pull.labels @?= [LabelName "cache:none", LabelName "review"]
            case pull.head of
                FromBranch h -> do
                    h.repo @?= RepoRef (Owner "author-a") (RepoName "game")
                    h.branch @?= BranchName "fix-exit-code"
                    renderSha h.sha @?= "4b250ee1167782a43c786007a7c2f1b1d223764e"
                other -> assertFailure $ "expected a branch head, got " <> show other
        , testCase "a pull request's body, link and the forge's draft reading" $ do
            pull <- decodeFile "pull-branch.json" decodePull
            (pull.body, pull.draft, pull.url) @?= ("A body.", False, "https://forge.test/upstream/game/pulls/12")
            drafted <- editFile "pull-branch.json" [] $ KeyMap.insert "draft" (Aeson.Bool True)
            ((.draft) <$> parseEither decodePull drafted) @?= Right True
            failsNaming "draft" decodePull =<< editFile "pull-branch.json" [] (KeyMap.delete "draft")
            failsNaming "body" decodePull =<< editFile "pull-branch.json" [] (KeyMap.delete "body")
        , testCase "an imported pull request: frozen head, merged, null lists" $ do
            pull <- decodeFile "pull-import.json" decodePull
            pull.state @?= Merged
            pull.locked @?= True
            (pull.requestedReviewers, pull.labels) @?= ([], [])
            case pull.head of
                FrozenImport sha -> renderSha sha @?= "7c7c932f0000000000000000000000000000abcd"
                other -> assertFailure $ "expected a frozen import, got " <> show other
        , testCase "a head whose repository is gone" $ do
            value <- editFile "pull-branch.json" ["head"] $ \h -> KeyMap.insert "repo" Aeson.Null h
            pull <- assertRight $ parseEither decodePull value
            case pull.head of
                HeadRepoGone branch _ -> branch @?= BranchName "fix-exit-code"
                other -> assertFailure $ "expected a gone repository, got " <> show other
        , testCase "state and merged combine; open and merged is refused" $ do
            let withState s m = editFile "pull-branch.json" [] $ KeyMap.insert "state" s . KeyMap.insert "merged" (Aeson.Bool m)
            closed <- withState "closed" False
            assertRight (parseEither decodePull closed) >>= (@?= Closed) . (.state)
            bad <- withState "open" True
            failsNaming "open and merged" decodePull bad
            unknown <- withState "draft" False
            failsNaming "\"draft\"" decodePull unknown
        , testCase "a short commit id is refused" $ do
            value <- editFile "pull-branch.json" ["head"] $ KeyMap.insert "sha" "4b250ee1"
            failsNaming "4b250ee1" decodePull value
        , testCase "every review state and reviewer kind" $ do
            reviews <- decodeFile "reviews.json" $ Aeson.withArray "reviews" (traverse decodeReview . foldr (:) [])
            map (.state) reviews @?= [Commented, Approved, ChangesRequested, PendingReview, ReviewRequested]
            map (.reviewId) reviews @?= map ReviewId [6495 .. 6499]
            map (.reviewer) reviews
                @?= [ ByUser (Login "reviewer-b")
                    , ByUser (Login "reviewer-c")
                    , ByUser (Login "reviewer-b")
                    , ByUser (Login "author-a")
                    , ByTeam (TeamName "maintainers")
                    ]
            map (.stale) reviews @?= [False, True, False, False, False]
            map (.dismissed) reviews @?= [False, False, True, False, False]
            -- A bare request carries "" for its commit and no submission time.
            fmap renderSha . (.commit) <$> drop 3 reviews
                @?= [Just "4b250ee1167782a43c786007a7c2f1b1d223764e", Nothing]
            (.submittedAt) (reviews !! 3) @?= Nothing
        , testCase "an unknown review state is refused, naming it" $
            failsNaming "\"DISMISSED\"" decodeReview $
                object
                    [ "id" .= (1 :: Int)
                    , "user" .= object ["login" .= ("x" :: Text)]
                    , "state" .= ("DISMISSED" :: Text)
                    , "stale" .= False
                    , "dismissed" .= False
                    ]
        , testProperty "every review state Forgejo has decodes from its wire name" $ property $ do
            state <- forAll $ Gen.filter (/= DismissedVerdict) Gen.enumBounded
            let wire = case state of
                    Approved -> "APPROVED"
                    ChangesRequested -> "REQUEST_CHANGES"
                    Commented -> "COMMENT"
                    PendingReview -> "PENDING"
                    ReviewRequested -> "REQUEST_REVIEW" :: Text
                    DismissedVerdict -> "none: GitHub's alone"
                review =
                    object
                        [ "id" .= (1 :: Int)
                        , "user" .= object ["login" .= ("x" :: Text)]
                        , "state" .= wire
                        , "stale" .= False
                        , "dismissed" .= False
                        , "body" .= ("" :: Text)
                        , "comments_count" .= (0 :: Int)
                        , "html_url" .= ("https://forge.test/r" :: Text)
                        ]
            ((.state) <$> parseEither decodeReview review) === Right state
        , testCase "a review's body, comment count and link" $ do
            reviews <- decodeFile "reviews.json" $ arrayOf decodeReview
            map (.body) (take 2 reviews) @?= ["", "ok"]
            map (.codeComments) reviews @?= [1, 0, 0, 0, 0]
            map (.url) (take 1 reviews) @?= ["https://forge.test/upstream/game/pulls/12#issuecomment-26495"]
        , testCase "diff-line comments: a new-file line, and a removed line with extra lines" $ do
            comments <- decodeFile "review-comments.json" $ arrayOf decodeReviewComment
            map (.line) comments @?= [OnNewLine 11, OnOldLine 40]
            map (.extraLines) comments @?= [0, 1]
            map (.path) comments @?= ["src/a.rs", "src/a.rs"]
            map (.review) comments @?= [ReviewId 4342, ReviewId 4342]
            map (.author) comments @?= [Login "author-a", Login "author-a"]
        , testCase "a diff-line comment with neither position is refused" $ do
            value <- editFile "review-comments.json" [] id
            case value of
                Aeson.Array items | first : _ <- toList items -> do
                    let bad = case first of
                            Aeson.Object o -> Aeson.Object $ KeyMap.insert "position" (Aeson.Number 0) o
                            other -> other
                    failsNaming "one must be set" decodeReviewComment bad
                _ -> assertFailure "expected an array"
        , testCase "threads: a pull request by its pull_request object, an issue without" $ do
            threads <- decodeFile "issues-updated.json" $ arrayOf decodeThread
            map (.number) threads @?= map ForgeNumber [12, 13, 14]
            map (.kind) threads @?= [PullThread, PullThread, IssueThread]
            map (.state) threads @?= [ThreadOpen, ThreadClosed, ThreadOpen]
            map (.author) threads @?= [Login "author-a", Login "reviewer-b", Login "reviewer-c"]
            map (.locked) threads @?= [False, False, False]
        , testCase "one thread, as the issue endpoint answers; locked when is_locked" $ do
            one <- decodeFile "issue.json" decodeThread
            (one.number, one.kind, one.state, one.locked) @?= (ForgeNumber 12, PullThread, ThreadOpen, False)
            locked <- editFile "issue.json" [] $ KeyMap.insert "is_locked" (Aeson.Bool True)
            ((.locked) <$> parseEither decodeThread locked) @?= Right True
            failsNaming "is_locked" decodeThread =<< editFile "issue.json" [] (KeyMap.delete "is_locked")
        , testCase "issue comments" $ do
            comments <- decodeFile "issue-comments.json" $ arrayOf decodeIssueComment
            map (.author) comments @?= [Login "reviewer-c", Login "author-a"]
            map (.body) comments @?= ["Did you try the other path?", "Yes, both."]
        , testCase "a timeline: comment, review, push, merge, close, reopen and others" $ do
            entries <- decodeFile "timeline.json" $ arrayOf' decodeTimelineEntry
            sha1 <- assertRight $ mkSha "5d773b796a0b2ede79936f9ef25ba1813332111f"
            sha2 <- assertRight $ mkSha "6e884c8a7b1b3fdf8a0a47cb2b6ca2924443222a"
            map (.event) entries
                @?= [ CommentAdded "Did you try the other path?"
                    , ReviewSubmitted (ReviewId 6495)
                    , HeadPushed Push {forced = False, commits = [sha1, sha2]}
                    , StateMerged
                    , OtherEvent CommitRef
                    , StateClosed
                    , StateReopened
                    , OtherEvent IssueRef
                    ]
            map (.actor) (take 3 entries) @?= map (Just . Login) ["reviewer-c", "reviewer-b", "person-e"]
        , testCase "an unknown timeline type is refused, naming it" $ do
            value <- editFile "timeline.json" [] id
            case value of
                Aeson.Array items | first : _ <- toList items -> do
                    let bad = case first of
                            Aeson.Object o -> Aeson.Object $ KeyMap.insert "type" "teleport" o
                            other -> other
                    failsNaming "\"teleport\"" decodeTimelineEntry bad
                _ -> assertFailure "expected an array"
        , testCase "every type Forgejo's timeline sends decodes" $ do
            value <- editFile "timeline.json" [] id
            first <- case value of
                Aeson.Array items | Aeson.Object o : _ <- toList items -> pure o
                _ -> assertFailure "expected an array of objects"
            let withType name =
                    Aeson.Object $
                        KeyMap.insert "type" (Aeson.String name) $
                            KeyMap.insert "review_id" (Aeson.Number 1) $
                                KeyMap.insert "body" (Aeson.String pushBody) first
                pushBody = "{\"is_force_push\":true,\"commit_ids\":[]}"
            mapM_ (assertRight . parseEither decodeTimelineEntry . withType) forgejoTimelineTypes
        , testProperty "each event's wire spelling reads back as the state it posts" $ property $ do
            event <- forAll Gen.enumBounded
            let review =
                    object
                        [ "id" .= (1 :: Int)
                        , "user" .= object ["login" .= ("x" :: Text)]
                        , "state" .= eventWire event
                        , "stale" .= False
                        , "dismissed" .= False
                        , "body" .= ("" :: Text)
                        , "comments_count" .= (0 :: Int)
                        , "html_url" .= ("https://forge.test/r" :: Text)
                        ]
            ((.state) <$> parseEither decodeReview review) === Right (eventState event)
        , testCase "the event spellings are Forgejo's, as read live in its replies" $
            map eventWire [Approve, RequestChanges, Comment] @?= ["APPROVED", "REQUEST_CHANGES", "COMMENT"]
        , testCase "a pending review's payload: new or old position, extra lines, the commit" $ do
            diff <- assertRight $ parsePrDiff aSha "diff --git a/f b/f\n--- a/f\n+++ b/f\n@@ -1,3 +1,3 @@\n a\n-b\n+c\n d\n"
            new <- assertRight $ locate diff $ CommentTarget "f" NewSide 3 (Just 2)
            old <- assertRight $ locate diff $ CommentTarget "f" OldSide 2 Nothing
            let payload = encodeNewReview NewReview {commit = aSha, body = "b", comments = [InlineComment new "n", InlineComment old "o"]}
            payload
                @?= object
                    [ "event" .= ("PENDING" :: Text)
                    , "body" .= ("b" :: Text)
                    , "commit_id" .= renderSha aSha
                    , "comments"
                        .= [ object ["path" .= ("f" :: Text), "body" .= ("n" :: Text), "new_position" .= (2 :: Int), "old_position" .= (0 :: Int), "extra_lines_count" .= (1 :: Int)]
                           , object ["path" .= ("f" :: Text), "body" .= ("o" :: Text), "new_position" .= (0 :: Int), "old_position" .= (2 :: Int), "extra_lines_count" .= (0 :: Int)]
                           ]
                    ]
            encodeSubmission RequestChanges "why" @?= object ["event" .= ("REQUEST_CHANGES" :: Text), "body" .= ("why" :: Text)]
        , testCase "a release with its assets" $ do
            release <- decodeFile "release.json" decodeRelease
            release.tag @?= Tag "v1.3.1-linux-rc.3"
            (release.publication, release.channel) @?= (Published, PreRelease)
            map (.name) release.assets
                @?= [AssetName "SHA256SUMS.txt", AssetName "game-v1.3.1-linux-rc.3-linux-FULL.zip"]
            map (.size) release.assets @?= [307, 133659886]
        , testCase "draft and pre-release are independent" $ do
            value <- editFile "release.json" [] $ KeyMap.insert "draft" (Aeson.Bool True) . KeyMap.insert "prerelease" (Aeson.Bool False)
            release <- assertRight $ parseEither decodeRelease value
            (release.publication, release.channel) @?= (Draft, Stable)
        , testCase "a missing required field is refused, naming it" $ do
            value <- editFile "release.json" [] $ KeyMap.delete "tag_name"
            failsNaming "tag_name" decodeRelease value
        , testCase "a release's id, target, author and asset ids" $ do
            release <- decodeFile "release.json" decodeRelease
            (release.releaseId, release.target, release.author) @?= (ReleaseId 61, "main", Login "upstream")
            map (.assetId) release.assets @?= [AssetId 1, AssetId 2]
            value <- editFile "release.json" [] $ KeyMap.delete "author"
            failsNaming "author" decodeRelease value
        , testCase "a tag's commit is its commit.sha, not the tag object's id" $ do
            sha <- decodeFile "tag.json" decodeTagCommit
            renderSha sha @?= "1111111111111111111111111111111111111111"
        , testCase "a branch's tip is its commit.id" $ do
            sha <- decodeFile "branch.json" decodeBranchCommit
            renderSha sha @?= "2222222222222222222222222222222222222222"
        , testCase "a new release is published and stable, its tag at the branch; an edit sends title and body only" $ do
            encodeNewRelease NewRelease {tag = Tag "t", target = BranchName "play-x", title = "T", body = "B", channel = Stable}
                @?= object
                    [ "tag_name" .= ("t" :: Text)
                    , "target_commitish" .= ("play-x" :: Text)
                    , "name" .= ("T" :: Text)
                    , "body" .= ("B" :: Text)
                    , "draft" .= False
                    , "prerelease" .= False
                    ]
            -- a test build's: a pre-release
            encodeNewRelease NewRelease {tag = Tag "t", target = BranchName "b", title = "T", body = "B", channel = PreRelease}
                @?= object
                    [ "tag_name" .= ("t" :: Text)
                    , "target_commitish" .= ("b" :: Text)
                    , "name" .= ("T" :: Text)
                    , "body" .= ("B" :: Text)
                    , "draft" .= False
                    , "prerelease" .= True
                    ]
            encodeReleaseEdit ReleaseEdit {title = "T", body = "B"} @?= object ["name" .= ("T" :: Text), "body" .= ("B" :: Text)]
        , testCase "a new pull request names its head owner:branch; no draft field (the title carries it)" $ do
            let new d = NewPull {headOwner = Login "me", headBranch = BranchName "me/topic", base = BranchName "main", title = "T", body = "B", draft = d}
            encodeNewPull (new True)
                @?= object
                    [ "head" .= ("me:me/topic" :: Text)
                    , "base" .= ("main" :: Text)
                    , "title" .= ("WIP: T" :: Text)
                    , "body" .= ("B" :: Text)
                    ]
            -- not a draft (control): the title as given
            encodeNewPull (new False)
                @?= object
                    [ "head" .= ("me:me/topic" :: Text)
                    , "base" .= ("main" :: Text)
                    , "title" .= ("T" :: Text)
                    , "body" .= ("B" :: Text)
                    ]
        , testCase "a title edit sends the title only; a comment its body; a request its users; a dismissal its message, priors off" $ do
            encodeTitleEdit "T" @?= object ["title" .= ("T" :: Text)]
            encodeNewComment "B" @?= object ["body" .= ("B" :: Text)]
            encodeReviewRequest [Login "a", Login "b"] @?= object ["reviewers" .= (["a", "b"] :: [Text])]
            encodeDismissal "M" @?= object ["message" .= ("M" :: Text), "priors" .= False]
        ]


-- | A commit id for payloads.
aSha :: Sha
aSha = either (error . show) id $ mkSha "4b250ee1167782a43c786007a7c2f1b1d223764e"


-- | Forgejo's timeline types, as its @models/issues/comment.go@
-- (@commentStrings@, branch v17.0/forgejo) lists them.
forgejoTimelineTypes :: [Text]
forgejoTimelineTypes =
    [ "comment"
    , "reopen"
    , "close"
    , "issue_ref"
    , "commit_ref"
    , "comment_ref"
    , "pull_ref"
    , "label"
    , "milestone"
    , "assignees"
    , "change_title"
    , "delete_branch"
    , "start_tracking"
    , "stop_tracking"
    , "add_time_manual"
    , "cancel_tracking"
    , "added_deadline"
    , "modified_deadline"
    , "removed_deadline"
    , "add_dependency"
    , "remove_dependency"
    , "code"
    , "review"
    , "lock"
    , "unlock"
    , "change_target_branch"
    , "delete_time_manual"
    , "review_request"
    , "merge_pull"
    , "pull_push"
    , "project"
    , "project_board"
    , "dismiss_review"
    , "change_issue_ref"
    , "pull_scheduled_merge"
    , "pull_cancel_scheduled_merge"
    , "pin"
    , "unpin"
    , "action_aggregator"
    ]


-- | Every entry of an array.
arrayOf :: (Value -> Parser a) -> Value -> Parser [a]
arrayOf decode = Aeson.withArray "array" $ traverse decode . toList


-- | Every non-null entry of an array, as a listing reads it.
arrayOf' :: (Value -> Parser a) -> Value -> Parser [a]
arrayOf' decode = Aeson.withArray "array" $ traverse decode . filter (/= Aeson.Null) . toList


-- | A fixture decoded with a decoder.
decodeFile :: FilePath -> (Value -> Parser a) -> IO a
decodeFile name decode = do
    value <- assertRight . eitherDecode =<< fixtureFile name
    assertRight $ parseEither decode value


-- | A fixture with one object inside it (at the key path) changed.
editFile :: FilePath -> [Aeson.Key] -> (Aeson.Object -> Aeson.Object) -> IO Value
editFile name keys change = do
    value <- assertRight . eitherDecode =<< fixtureFile name
    pure $ go keys value
  where
    go [] (Aeson.Object o) = Aeson.Object $ change o
    go (k : rest) (Aeson.Object o) = Aeson.Object $ maybe o (\v -> KeyMap.insert k (go rest v) o) $ KeyMap.lookup k o
    go _ other = other


-- | Decoding fails, and the message contains the fragment.
failsNaming :: (Show a) => String -> (Value -> Parser a) -> Value -> IO ()
failsNaming fragment decode value = do
    err <- assertLeft $ parseEither decode value
    if fragment `isInfixOf` err
        then pure ()
        else assertFailure $ "expected " <> show fragment <> " in " <> show err
