{- | The effects' GitHub interpreters against a local server laid out as
GitHub is (under @/api/v3@, uploads under @/api/uploads@, GraphQL at
@/api/graphql@), answering with the recorded GitHub replies, and the
fakes (with a GitHub world) for the same program: equal results. Where
GitHub's answer takes more than one request (a filtered listing is a
search and a read per match; a review's comment count; a peeled tag;
marking ready), the requests are checked too.
-}
module LarpTools.Forge.GitHubEffectsTest
    ( tests
    ) where

import Control.Monad (void)
import Data.Aeson (Value, eitherDecode)
import Data.Aeson.Types (Parser, parseEither)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Effectful (Eff, IOE, runEff, runPureEff, (:>))
import Effectful.State.Static.Local (State)
import Network.HTTP.Types (status200, status201, status204, status404)
import Network.Wai (Response)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.IORef qualified
import Data.Map.Strict qualified as Map
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import LarpTools.Assert (assertRight)
import LarpTools.Fake
    ( FakeCall
    , World (..)
    , emptyWorld
    , runFake
    , runIssuesFake
    , runLogCollect
    , runPullWritesFake
    , runPullsFake
    , runRefWritesFake
    , runRefsFake
    , runReviewsFake
    , runTimelineFake
    )
import LarpTools.Fixture (Recorded (..), fakeClock, fixtureFile, jsonReply, testClientOf, testToken, withFixture)
import LarpTools.Forge.Effect.Issues (Issues, getThread, listUpdatedSince, runIssuesHttp)
import LarpTools.Forge.Effect.PackageWrites (deletePackageVersion, runPackageWritesHttp)
import LarpTools.Forge.Effect.Packages (getQuota, runPackagesHttp)
import LarpTools.Forge.Effect.PullWrites (createPull, markReady, runPullWritesHttp)
import LarpTools.Forge.Effect.Pulls (Pulls, getDiff, getPull, getReadiness, listPulls, runPullsHttp, searchQuery)
import LarpTools.Forge.Effect.RefWrites (deleteBranch, deleteTag, runRefWritesHttp)
import LarpTools.Forge.Effect.Refs (Refs, getBranchCommit, getTagCommit, runRefsHttp)
import LarpTools.Forge.Effect.ReleaseWrites (createRelease, deleteAsset, deleteRelease, runReleaseWritesHttp, uploadAsset)
import LarpTools.Forge.Effect.Releases (getReleaseByTag, runReleasesHttp)
import LarpTools.Forge.Effect.ReviewWrites (createPendingReview, runReviewWritesHttp, submitReview)
import LarpTools.Forge.Effect.ReviewerWrites (dismissReview, requestReviewers, runReviewerWritesHttp)
import LarpTools.Forge.Effect.Reviews (Reviews, getReview, listReviewComments, listReviews, runReviewsHttp)
import LarpTools.Forge.Effect.Server (getCurrentUser, getServerVersion, runServerHttp)
import LarpTools.Forge.Effect.Timeline (getTimeline, runTimelineHttp)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client)
import LarpTools.Forge.Issue (Thread)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Package (PackageName (..), PackageVersion (..))
import LarpTools.Forge.Pull (MergeStatus (..), NewPull (..), PullFilter (..), PullQuery (..), PullRequest (..), Readiness (..), ReviewDecision (..))
import LarpTools.Forge.Release (Asset (..), AssetId (..), AssetName (..), Channel (..), NewRelease (..), Release (..), ReleaseId (..))
import LarpTools.Forge.Review (NewReview (..), PostedLine (..), Review (..), ReviewComment (..), ReviewCommentId (..), ReviewEvent (..), ReviewId (..))
import LarpTools.Forge.Timeline (TimelineEntry (..))
import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), HostId (..), Login (..), Owner (..), RepoName (..), RepoRef (..), Sha, Tag (..), mkSha, renderSha)
import LarpTools.Forge.Wire.GitHub (decodePull, decodeReview, decodeReviewComment, decodeThread, decodeTimelineEntry, joinMergeCloses, readinessQuery)
import LarpTools.Log (Log)


tests :: TestTree
tests =
    testGroup
        "GitHub effects"
        [ reads'
        , listings
        , writes
        ]


reads' :: TestTree
reads' =
    testGroup
        "reads"
        [ testCase "getPull and getThread: found, and missing as NotFound at the fake's path" $ do
            raw <- gh "pull-open.json"
            pull <- decoded decodePull raw
            issueRaw <- gh "issue.json"
            thread <- decoded decodeThread issueRaw
            let world = ghWorld {pulls = Map.fromList [(repo, [pull])], threads = Map.fromList [(repo, [thread])]}
                handler r = pure $ case drop 2 r.path of
                    ["repos", "upstream", "game", "pulls", "5821"] -> ok raw
                    ["repos", "upstream", "game", "issues", "5831"] -> ok issueRaw
                    _ -> missing
                program :: (Pulls :> es, Issues :> es) => Eff es (Either ApiFailure PullRequest, Either ApiFailure PullRequest, Either ApiFailure Thread)
                program = (,,) <$> getPull repo (ForgeNumber 5821) <*> getPull repo (ForgeNumber 1) <*> getThread repo (ForgeNumber 5831)
            real <- viaServer handler $ \c -> runIssuesHttp c $ runPullsHttp c program
            real @?= fake world (runIssuesFake $ runPullsFake program)
            let (got, _, _) = real
            got @?= Right pull
        , testCase "getDiff asks for the diff media type at the pull request's own path" $ do
            let diff = "diff --git a/x b/x\n"
                world = ghWorld {diffs = Map.fromList [((repo, ForgeNumber 5821), diff)]}
            (real, seen) <- viaServerSeen (\_ -> pure $ jsonReply status200 [] $ LBS.fromStrict diff') $ \c -> runPullsHttp c $ getDiff repo (ForgeNumber 5821)
            real @?= fake world (runPullsFake $ getDiff repo (ForgeNumber 5821))
            map (\r -> (drop 2 r.path, lookup "accept" r.headers)) seen @?= [(["repos", "upstream", "game", "pulls", "5821"], Just "application/vnd.github.diff")]
        , testCase "getReadiness: one GraphQL query for the numbers, owner and name as variables; none for no numbers" $ do
            raw <- gh "readiness.json"
            let numbers = map ForgeNumber [5, 7, 9]
                expected =
                    Map.fromList
                        [ (ForgeNumber 5, Readiness (Just ReviewRequired) (Just StatusBlocked))
                        , (ForgeNumber 7, Readiness Nothing Nothing)
                        , (ForgeNumber 9, Readiness (Just ReviewApproved) (Just StatusClean))
                        ]
                world = ghWorld {pullReadiness = Map.fromList [((repo, k), r) | (k, r) <- Map.toList expected]}
                handler r = pure $ case drop 1 r.path of
                    ["graphql"] -> ok raw
                    _ -> missing
            (real, seen) <- viaServerSeen handler $ \c -> runPullsHttp c $ (,) <$> getReadiness repo numbers <*> getReadiness repo []
            real @?= fake world (runPullsFake $ (,) <$> getReadiness repo numbers <*> getReadiness repo [])
            fst real @?= Right (Just expected)
            snd real @?= Right (Just Map.empty)
            map (\r -> (r.method, drop 1 r.path)) seen @?= [("POST", ["graphql"])]
            case [Aeson.decode r.body | r <- seen] of
                [Just (Aeson.Object o)] -> do
                    KeyMap.lookup "variables" o @?= Just (Aeson.object ["owner" Aeson..= ("upstream" :: Text), "name" Aeson..= ("game" :: Text)])
                    KeyMap.lookup "query" o @?= Just (Aeson.String $ readinessQuery numbers)
                other -> assertFailure $ "expected one GraphQL body, got " <> show other
        , testCase "reviews: each with its comment count from the pull request's comments; one review counts its own" $ do
            reviewsRaw <- gh "reviews.json"
            commentsRaw <- gh "review-comments.json"
            -- the first comment belongs to the approval: its count is 1
            comments <- relabel commentsRaw
            let counted (ReviewId 6286575993) = 1
                counted _ = 0
            rs <- decoded (arrayOf $ decodeReview counted) reviewsRaw
            cs <- decoded (arrayOf decodeReviewComment) comments
            let approval = ReviewId 6286575993
                mine = [c | c <- cs, c.review == approval]
                world = ghWorld {reviews = Map.fromList [((repo, n), rs)], reviewComments = Map.fromList [((repo, n, approval), mine)]}
                handler r = pure $ case drop 2 r.path of
                    ["repos", "upstream", "game", "pulls", "5714", "reviews"] -> ok reviewsRaw
                    ["repos", "upstream", "game", "pulls", "5714", "comments"] -> ok comments
                    ["repos", "upstream", "game", "pulls", "5714", "reviews", "6286575993"] -> ok $ Aeson.encode $ index 1 reviewsRaw
                    ["repos", "upstream", "game", "pulls", "5714", "reviews", "6286575993", "comments"] -> ok $ Aeson.encode [index 0 comments]
                    _ -> missing
                program :: (Reviews :> es) => Eff es (Either ApiFailure [Review], Either ApiFailure Review, Either ApiFailure [ReviewComment])
                program = (,,) <$> listReviews repo n <*> getReview repo n approval <*> listReviewComments repo n approval
            real <- viaServer handler $ \c -> runReviewsHttp c program
            real @?= fake world (runReviewsFake program)
            let (listed, one, _) = real
            fmap (map (.codeComments)) listed @?= Right [0, 1, 0]
            fmap (.codeComments) one @?= Right 1
        , testCase "a review's comments come from the pull request's listing, never the per-review reply, which names no line" $ do
            listing <- gh "pull-comments.json"
            legacy <- gh "review-comments-legacy.json"
            let pr = ForgeNumber 3753
                handler r = pure $ case drop 2 r.path of
                    ["repos", "upstream", "game", "pulls", "3753", "comments"] -> ok listing
                    ["repos", "upstream", "game", "pulls", "3753", "reviews", _, "comments"] -> ok legacy
                    _ -> missing
                program :: (Reviews :> es) => Eff es (Either ApiFailure [ReviewComment], Either ApiFailure [ReviewComment])
                program = (,) <$> listReviewComments repo pr (ReviewId 6301963162) <*> listReviewComments repo pr (ReviewId 6265035846)
            (real, seen) <- viaServerSeen handler $ \c -> runReviewsHttp c program
            let (one, outdated) = real
            -- the listing holds seven comments of three reviews: one is this review's
            fmap (map (\c -> (c.commentId, c.line))) one @?= Right [(ReviewCommentId 4890280013, OnNewLine 1031)]
            -- three of five are outdated: where they were (the first a two-line range)
            fmap (map (\c -> (c.line, c.extraLines))) outdated @?= Right (zip (map OnNewLine [538, 1087, 571, 580, 1145]) [1, 0, 0, 0, 0])
            map (drop 2 . (.path)) seen @?= replicate 2 ["repos", "upstream", "game", "pulls", "3753", "comments"]
            cs <- decoded (arrayOf decodeReviewComment) listing
            let world = ghWorld {reviewComments = Map.fromListWith (flip (<>)) [((repo, pr, c.review), [c]) | c <- cs]}
            real @?= fake world (runReviewsFake program)
        , testCase "timeline: no since sent; the window, the merge's close and the other events applied here" $ do
            raw <- gh "timeline.json"
            entries <- joinMergeCloses . catMaybes <$> decoded (arrayOf decodeTimelineEntry) raw
            let since = UTCTime (fromGregorian 2026 12 10) (19 * 3600 + 10 * 60)
                world = ghWorld {timelines = Map.fromList [((repo, n), entries)]}
            (real, seen) <- viaServerSeen (\_ -> pure $ ok raw) $ \c -> runTimelineHttp c $ getTimeline repo n since
            real @?= fake world (runTimelineFake $ getTimeline repo n since)
            fmap (map (.entryId)) real @?= Right (map (.entryId) $ filter ((>= since) . (.at)) entries)
            map (.query) seen @?= ["?per_page=100"]
        , testCase "updated threads: state all and since, per_page" $ do
            raw <- gh "issues.json"
            (_, seen) <- viaServerSeen (\_ -> pure $ ok raw) $ \c -> runIssuesHttp c $ listUpdatedSince repo (UTCTime (fromGregorian 2026 12 10) 0)
            map (.query) seen @?= ["?state=all&since=2026-12-10T00%3A00%3A00Z&per_page=100"]
        , testCase "refs: a lightweight tag; an annotated one peeled; a branch with a slash; a missing tag" $ do
            tagRaw <- gh "tag-ref.json"
            branchRaw <- gh "branch.json"
            annotated <- edit tagRaw $ \o -> KeyMap.insert "object" (Aeson.object ["sha" Aeson..= tagObject, "type" Aeson..= ("tag" :: Text)]) o
            let handler r = pure $ case drop 2 r.path of
                    ["repos", "upstream", "game", "git", "ref", "tags", "light"] -> ok tagRaw
                    ["repos", "upstream", "game", "git", "ref", "tags", "heavy"] -> ok annotated
                    ["repos", "upstream", "game", "git", "tags", t] | t == tagObject -> ok tagRaw
                    ["repos", "upstream", "game", "branches", "me/topic"] -> ok branchRaw
                    _ -> missing
                program :: (Refs :> es) => Eff es (Either ApiFailure Sha, Either ApiFailure Sha, Either ApiFailure Sha, Either ApiFailure Sha)
                program = (,,,) <$> getTagCommit repo (Tag "light") <*> getTagCommit repo (Tag "heavy") <*> getBranchCommit repo (BranchName "me/topic") <*> getTagCommit repo (Tag "none")
            (light, heavy, branch, none) <- viaServer handler $ \c -> runRefsHttp c program
            let world =
                    ghWorld
                        { tags = Map.fromList [((repo, Tag "light"), tagCommit), ((repo, Tag "heavy"), tagCommit)]
                        , branches = Map.fromList [((repo, BranchName "me/topic"), branchCommit)]
                        }
                (fLight, fHeavy, fBranch, fNone) = fake world $ runRefsFake program
            (light, heavy, branch) @?= (fLight, fHeavy, fBranch)
            light @?= Right tagCommit
            notFound none @?= True
            notFound fNone @?= True
        , testCase "a release by tag, and the server's versions and user" $ do
            releaseRaw <- gh "release-test.json"
            versionsRaw <- gh "versions.json"
            userRaw <- gh "user.json"
            let handler r = pure $ case drop 2 r.path of
                    ["repos", "upstream", "game", "releases", "tags", "test-view-age-a7fa4839"] -> ok releaseRaw
                    ["versions"] -> ok versionsRaw
                    ["user"] -> ok userRaw
                    _ -> missing
            (release, version, user) <- viaServer handler $ \c ->
                runServerHttp c $ runReleasesHttp c $ (,,) <$> getReleaseByTag repo (Tag "test-view-age-a7fa4839") <*> getServerVersion <*> getCurrentUser
            fmap (.channel) release @?= Right PreRelease
            void version @?= Right ()
            user @?= Right (Login "fork-owner")
        ]
  where
    n = ForgeNumber 5714
    diff' = "diff --git a/x b/x\n"
    tagObject = "1111111111111111111111111111111111111111"
    tagCommit = commitId "722913d3a84a795654a0d8986c37a24dcd890801"
    branchCommit = commitId "0892dc2e1f08e39cccb1cf9d0efb20a7cf2f5543"
    -- The recorded comments, the first one moved to the approval.
    relabel raw = case eitherDecode raw of
        Right (Aeson.Array items) -> case toList items of
            Aeson.Object first : rest ->
                pure $ Aeson.encode $ Aeson.Object (KeyMap.insert "pull_request_review_id" (Aeson.Number 6286575993) first) : rest
            _ -> assertFailure "no comments"
        _ -> assertFailure "not an array"
    index i raw = case eitherDecode raw of
        Right (Aeson.Array items) -> toList items !! i
        _ -> Aeson.Null
    notFound = \case
        Left (NotFound _) -> True
        _ -> False


listings :: TestTree
listings =
    testGroup
        "pull request listings"
        [ testCase "unfiltered: the pulls listing; filtered: a search, then each match read whole, kept when exact" $ do
            openRaw <- gh "pull-open.json"
            draftRaw <- gh "pull-draft.json"
            open <- decoded decodePull openRaw
            draft <- decoded decodePull draftRaw
            listRaw <- gh "pulls.json"
            let world = ghWorld {pulls = Map.fromList [(repo, [open, draft])]}
                search numbers = ok $ Aeson.encode $ Aeson.object ["total_count" Aeson..= length numbers, "incomplete_results" Aeson..= False, "items" Aeson..= [Aeson.object ["number" Aeson..= k] | k <- numbers]]
                handler r = pure $ case drop 2 r.path of
                    -- the search matches both by words; only one is exact
                    ["search", "issues"] -> search [5821 :: Int, 5721]
                    ["repos", "upstream", "game", "pulls", "5821"] -> ok openRaw
                    ["repos", "upstream", "game", "pulls", "5721"] -> ok draftRaw
                    ["repos", "upstream", "game", "pulls"] -> ok listRaw
                    _ -> missing
                byPoster = PullQuery OnlyOpen (Just $ Login "fork-owner") Nothing
                byHead = PullQuery AnyState Nothing (Just $ BranchName "feature-3")
                program :: (Pulls :> es) => Eff es (Either ApiFailure [PullRequest], Either ApiFailure [PullRequest])
                program = (,) <$> listPulls repo byPoster <*> listPulls repo byHead
            (real, seen) <- viaServerSeen handler $ \c -> runPullsHttp c program
            real @?= fake world (runPullsFake program)
            real @?= (Right [open], Right [draft])
            [r.query | r <- seen, drop 2 r.path == ["search", "issues"]]
                @?= ["?q=repo%3Aupstream%2Fgame%20is%3Apr%20is%3Aopen%20author%3Afork-owner&per_page=100", "?q=repo%3Aupstream%2Fgame%20is%3Apr%20head%3Afeature-3&per_page=100"]
            (unfiltered, seen') <- viaServerSeen handler $ \c -> runPullsHttp c $ listPulls repo (PullQuery AnyState Nothing Nothing)
            fmap (map (.number)) unfiltered @?= Right [ForgeNumber 5821, ForgeNumber 5811]
            map (.query) seen' @?= ["?state=all&per_page=100"]
        , testCase "searchQuery: the repository, pull requests, the state, the author and the head" $ do
            searchQuery repo (PullQuery OnlyClosed (Just $ Login "a") (Just $ BranchName "b")) @?= "repo:upstream/game is:pr is:closed author:a head:b"
            searchQuery repo (PullQuery AnyState Nothing Nothing) @?= "repo:upstream/game is:pr"
        ]


writes :: TestTree
writes =
    testGroup
        "writes"
        [ testCase "a draft pull request: the draft flag sent, the title as given" $ do
            openRaw <- gh "pull-open.json"
            (result, seen) <- viaServerSeen (\_ -> pure $ jsonReply status201 [] openRaw) $ \c ->
                runPullWritesHttp c $ createPull repo NewPull {headOwner = Login "fork-owner", headBranch = BranchName "feature-2", base = BranchName "main", title = "T", body = "B", draft = True}
            _ <- assertRight result
            [b | r <- seen, Just b <- [Aeson.decode r.body :: Maybe Value]]
                @?= [Aeson.object ["head" Aeson..= ("fork-owner:feature-2" :: Text), "base" Aeson..= ("main" :: Text), "title" Aeson..= ("T" :: Text), "body" Aeson..= ("B" :: Text), "draft" Aeson..= True]]
        , testCase "markReady: the node id read, the GraphQL mutation with it, the pull request read again" $ do
            draftRaw <- gh "pull-draft.json"
            ready <- edit draftRaw $ KeyMap.insert "draft" (Aeson.Bool False)
            draftPull <- decoded decodePull draftRaw
            readCount <- newCounter
            let handler r = case drop 1 r.path of
                    ["graphql"] -> pure $ ok "{\"data\":{\"markPullRequestReadyForReview\":{\"pullRequest\":{\"isDraft\":false}}}}"
                    ["v3", "repos", "upstream", "game", "pulls", "5721"] -> do
                        k <- readCount
                        pure $ ok $ if k == 1 then draftRaw else ready
                    _ -> pure missing
            (result, seen) <- viaServerSeen handler $ \c -> runPullWritesHttp c $ markReady repo (ForgeNumber 5721)
            let world = ghWorld {pulls = Map.fromList [(repo, [draftPull])]}
            fmap (.draft) result @?= Right False
            fmap (.draft) (fake world $ runPullWritesFake $ markReady repo (ForgeNumber 5721)) @?= Right False
            map (\r -> (r.method, drop 1 r.path)) seen
                @?= [("GET", ["v3", "repos", "upstream", "game", "pulls", "5721"]), ("POST", ["graphql"]), ("GET", ["v3", "repos", "upstream", "game", "pulls", "5721"])]
            case [Aeson.decode r.body | r <- seen, r.method == "POST"] of
                [Just (Aeson.Object o)] -> KeyMap.lookup "variables" o @?= Just (Aeson.object ["id" Aeson..= nodeIdOf draftRaw])
                other -> assertFailure $ "expected one GraphQL body, got " <> show other
        , testCase "markReady: an answer that is still a draft fails as GraphQL's, nothing more read" $ do
            draftRaw <- gh "pull-draft.json"
            let handler r = pure $ case drop 1 r.path of
                    ["graphql"] -> ok "{\"data\":{\"markPullRequestReadyForReview\":{\"pullRequest\":{\"isDraft\":true}}}}"
                    ["v3", "repos", "upstream", "game", "pulls", "5721"] -> ok draftRaw
                    _ -> missing
            (result, seen) <- viaServerSeen handler $ \c -> runPullWritesHttp c $ markReady repo (ForgeNumber 5721)
            case result of
                Left (GraphQLErrors _ _) -> pure ()
                other -> assertFailure $ "expected GraphQLErrors, got " <> show (fmap (.number) other)
            length seen @?= 2
        , testCase "a review request and a dismissal: () and the PUT with DISMISS, the review read back" $ do
            reviewsRaw <- gh "reviews.json"
            openRaw <- gh "pull-open.json"
            let handler r = pure $ case (r.method, drop 2 r.path) of
                    ("POST", ["repos", "upstream", "game", "pulls", "5821", "requested_reviewers"]) -> jsonReply status201 [] openRaw
                    ("PUT", ["repos", "upstream", "game", "pulls", "5821", "reviews", "6286575993", "dismissals"]) -> ok "{}"
                    ("GET", ["repos", "upstream", "game", "pulls", "5821", "reviews", "6286575993"]) -> ok $ Aeson.encode $ dismissedOf reviewsRaw
                    ("GET", ["repos", "upstream", "game", "pulls", "5821", "reviews", "6286575993", "comments"]) -> ok "[]"
                    _ -> missing
            ((asked, dismissed), seen) <- viaServerSeen handler $ \c ->
                runReviewerWritesHttp c $ (,) <$> requestReviewers repo (ForgeNumber 5821) (Login "user-b" :| []) <*> dismissReview repo (ForgeNumber 5821) (ReviewId 6286575993) "m"
            asked @?= Right ()
            fmap (\r -> (r.dismissed, r.codeComments)) dismissed @?= Right (True, 0)
            [Aeson.decode r.body | r <- seen, r.method == "PUT"] @?= [Just $ Aeson.object ["message" Aeson..= ("m" :: Text), "event" Aeson..= ("DISMISS" :: Text)]]
        , testCase "a pending review: created without an event, submitted at /events, each read back with its count" $ do
            reviewsRaw <- gh "reviews.json"
            let handler r = pure $ case (r.method, drop 2 r.path) of
                    ("POST", ["repos", "upstream", "game", "pulls", "5714", "reviews"]) -> ok $ Aeson.encode $ index 0 reviewsRaw
                    ("POST", ["repos", "upstream", "game", "pulls", "5714", "reviews", "6286472854", "events"]) -> ok $ Aeson.encode $ index 0 reviewsRaw
                    ("GET", ["repos", "upstream", "game", "pulls", "5714", "reviews", "6286472854"]) -> ok $ Aeson.encode $ index 0 reviewsRaw
                    ("GET", ["repos", "upstream", "game", "pulls", "5714", "reviews", "6286472854", "comments"]) -> ok "[{\"pull_request_review_id\":6286472854}]"
                    _ -> missing
                new = NewReview {commit = commitId "1111111111111111111111111111111111111111", body = "b", comments = []}
            ((created, submitted), seen) <- viaServerSeen handler $ \c ->
                runReviewWritesHttp c $ (,) <$> createPendingReview repo (ForgeNumber 5714) new <*> submitReview repo (ForgeNumber 5714) (ReviewId 6286472854) Comment "b"
            fmap (.codeComments) created @?= Right 1
            fmap (.reviewId) submitted @?= Right (ReviewId 6286472854)
            [o | r <- seen, r.method == "POST", Just (Aeson.Object o) <- [Aeson.decode r.body]]
                @?= [ KeyMap.fromList [("commit_id", Aeson.String $ renderSha new.commit), ("body", "b"), ("comments", Aeson.Array mempty)]
                    , KeyMap.fromList [("event", "COMMENT"), ("body", "b")]
                    ]
        , testCase "releases: a pre-release created; an asset uploaded raw to the upload root; an asset and a release deleted; refs deleted" $
            withSystemTempDirectory "gh-upload" $ \dir -> do
                releaseRaw <- gh "release-test.json"
                let zip' = dir </> "b.zip"
                LBS.writeFile zip' "bytes"
                let handler r = pure $ case (r.method, drop 1 r.path) of
                        ("POST", ["v3", "repos", "fork-owner", "game", "releases"]) -> jsonReply status201 [] releaseRaw
                        ("POST", ["uploads", "repos", "fork-owner", "game", "releases", "477658997", "assets"]) ->
                            jsonReply status201 [] "{\"id\":9,\"name\":\"b.zip\",\"size\":5,\"browser_download_url\":\"https://github.test/d/b.zip\"}"
                        ("DELETE", _) -> jsonReply status204 [] ""
                        _ -> missing
                    new = NewRelease {tag = Tag "test-x", target = BranchName "test/x", title = "T", body = "B", channel = PreRelease}
                ((made, asset, gone, deleted, tagGone, branchGone), seen) <- viaServerSeen handler $ \c ->
                    runRefWritesHttp c . runReleaseWritesHttp c $
                        (,,,,,)
                            <$> createRelease fork new
                            <*> uploadAsset fork (ReleaseId 477658997) (AssetName "b.zip") zip'
                            <*> deleteAsset fork (ReleaseId 477658997) (AssetId 9)
                            <*> deleteRelease fork (ReleaseId 477658997)
                            <*> deleteTag fork (Tag "test-x")
                            <*> deleteBranch fork (BranchName "test/x")
                fmap (.channel) made @?= Right PreRelease
                fmap (.size) asset @?= Right 5
                (gone, deleted, tagGone, branchGone) @?= (Right (), Right (), Right (), Right ())
                case [r | r <- seen, drop 1 r.path == ["uploads", "repos", "fork-owner", "game", "releases", "477658997", "assets"]] of
                    [u] -> do
                        u.query @?= "?name=b.zip"
                        u.body @?= "bytes"
                        lookup "content-type" u.headers @?= Just "application/octet-stream"
                    other -> assertFailure $ "expected one upload, got " <> show (length other)
                [drop 2 r.path | r <- seen, r.method == "DELETE"]
                    @?= [ ["repos", "fork-owner", "game", "releases", "assets", "9"]
                        , ["repos", "fork-owner", "game", "releases", "477658997"]
                        , ["repos", "fork-owner", "game", "git", "refs", "tags", "test-x"]
                        , ["repos", "fork-owner", "game", "git", "refs", "heads", "test", "x"]
                        ]
                case [Aeson.decode r.body | r <- seen, r.method == "POST", drop 1 r.path == ["v3", "repos", "fork-owner", "game", "releases"]] of
                    [Just (Aeson.Object o)] -> (KeyMap.lookup "prerelease" o, KeyMap.lookup "make_latest" o) @?= (Just (Aeson.Bool True), Just "false")
                    other -> assertFailure $ "expected one create, got " <> show other
        , testCase "the fake deletes refs as the forge does: a missing one is NotFound (control: a present one goes)" $ do
            let world = ghWorld {tags = Map.fromList [((fork, Tag "t"), commitId "1111111111111111111111111111111111111111")]}
                (results, _, _) = runPureEff $ runFake world $ runRefWritesFake $ (,) <$> deleteTag fork (Tag "t") <*> deleteTag fork (Tag "t")
            fst results @?= Right ()
            case snd results of
                Left (NotFound _) -> pure ()
                other -> assertFailure $ "expected NotFound, got " <> show other
        , testCase "packages on GitHub: unsupported, nothing sent" $ do
            (result, seen) <- viaServerSeen (\_ -> pure missing) $ \c ->
                runPackageWritesHttp c $ runPackagesHttp c $ (,) <$> getQuota <*> deletePackageVersion (Owner "o") (PackageName "larp-test") (PackageVersion "v")
            case result of
                (Left (Unsupported (HostId "fixture") _), Left (Unsupported _ _)) -> pure ()
                other -> assertFailure $ "expected Unsupported twice, got " <> show other
            length seen @?= 0
        ]
  where
    nodeIdOf raw = case eitherDecode raw of
        Right (Aeson.Object o) -> KeyMap.lookup "node_id" o
        _ -> Nothing
    dismissedOf raw = case index 1 raw of
        Aeson.Object o -> Aeson.Object $ KeyMap.insert "state" "DISMISSED" o
        other -> other
    index i raw = case eitherDecode raw of
        Right (Aeson.Array items) -> toList items !! i
        _ -> Aeson.Null


repo, fork :: RepoRef
repo = RepoRef (Owner "upstream") (RepoName "game")
fork = RepoRef (Owner "fork-owner") (RepoName "game")


-- | An empty world that follows GitHub's ways.
ghWorld :: World
ghWorld = emptyWorld {forge = GitHub}


-- | Run a program through the GitHub interpreters against the server.
viaServer :: (Recorded -> IO Response) -> (Client -> Eff '[Log, IOE] a) -> IO a
viaServer handler program = fst <$> viaServerSeen handler program


-- | 'viaServer', and the requests the server saw.
viaServerSeen :: (Recorded -> IO Response) -> (Client -> Eff '[Log, IOE] a) -> IO (a, [Recorded])
viaServerSeen handler program =
    withFixture handler $ \port seen -> do
        (clock, _) <- fakeClock
        client <- testClientOf GitHub port (Just testToken) 0 clock
        a <- fst <$> runEff (runLogCollect $ program client)
        (a,) <$> seen


-- | A program's result on the fakes.
fake :: World -> Eff '[State World, State [FakeCall]] a -> a
fake world program =
    let (a, _, _) = runPureEff $ runFake world program
     in a


-- | A counter: 1 on the first call, then 2, and so on.
newCounter :: IO (IO Int)
newCounter = do
    ref <- Data.IORef.newIORef (0 :: Int)
    pure $ Data.IORef.atomicModifyIORef' ref $ \k -> (k + 1, k + 1)


gh :: FilePath -> IO LBS.ByteString
gh name = fixtureFile $ "github/" <> name


edit :: LBS.ByteString -> (Aeson.Object -> Aeson.Object) -> IO LBS.ByteString
edit raw change = case eitherDecode raw of
    Right (Aeson.Object o) -> pure $ Aeson.encode $ Aeson.Object $ change o
    other -> assertFailure $ "not an object: " <> show (void other)


ok :: LBS.ByteString -> Response
ok = jsonReply status200 []


missing :: Response
missing = jsonReply status404 [] "{\"message\":\"Not Found\"}"


decoded :: (Value -> Parser a) -> LBS.ByteString -> IO a
decoded decode raw = do
    value <- assertRight $ eitherDecode raw
    assertRight $ parseEither decode value


arrayOf :: (Value -> Parser a) -> Value -> Parser [a]
arrayOf decode = Aeson.withArray "array" $ traverse decode . toList


commitId :: Text -> Sha
commitId = either (error . show) id . mkSha
