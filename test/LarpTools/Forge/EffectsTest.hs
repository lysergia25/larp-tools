{- | The effects' real interpreters against a local server answer as their
fakes do for the same world, so tests written on the fakes hold for the
forge. Each case runs one program through both and compares; where the
forge filters by a query (a time, a poster), the local server checks the
query it got and the fake's filter is exercised with a decoy.
-}
module LarpTools.Forge.EffectsTest
    ( tests
    ) where

import Data.Aeson (Value, eitherDecode)
import Data.Aeson.Types (Parser, parseEither)
import Data.Either (rights)
import Data.Foldable (toList)
import Data.IORef (modifyIORef, newIORef, readIORef, writeIORef)
import Data.Time (UTCTime (..), fromGregorian)
import Effectful (Eff, IOE, runEff, runPureEff, (:>))
import Effectful.State.Static.Local (State)
import Network.HTTP.Types (status200, status204, status404)
import Network.Wai (Response, responseLBS)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Assert (assertRight)
import LarpTools.Fake
    ( FakeCall
    , World (..)
    , emptyWorld
    , runFake
    , runIssuesFake
    , runLogCollect
    , runPullsFake
    , runRefsFake
    , runReleasesFake
    , runReviewWritesFake
    , runReviewsFake
    , runTimelineFake
    )
import LarpTools.Fixture (Recorded (..), fixtureFile, jsonReply, testClient, withFixture)
import LarpTools.Forge.Effect.Issues (Issues, listIssueComments, listUpdatedSince, runIssuesHttp)
import LarpTools.Forge.Effect.Pulls (Pulls, getDiff, getPull, listPulls, runPullsHttp)
import LarpTools.Forge.Effect.Refs (Refs, getBranchCommit, getTagCommit, runRefsHttp)
import LarpTools.Forge.Effect.ReleaseWrites (deleteAsset, editRelease, runReleaseWritesHttp)
import LarpTools.Forge.Effect.Releases (Releases, getLatestRelease, getReleaseByTag, runReleasesHttp)
import LarpTools.Forge.Effect.ReviewWrites (ReviewWrites, createPendingReview, runReviewWritesHttp, submitReview)
import LarpTools.Forge.Effect.Reviews (Reviews, getReview, listReviewComments, listReviews, runReviewsHttp)
import LarpTools.Forge.Effect.Timeline (Timeline, getTimeline, runTimelineHttp)
import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client)
import LarpTools.Forge.Issue (IssueComment, Thread)
import LarpTools.Forge.Pull (PullFilter (..), PullQuery (..), PullRequest)
import LarpTools.Forge.Release (AssetId (..), Release (..), ReleaseEdit (..), ReleaseId (..))
import LarpTools.Forge.Review (NewReview (..), Review (..), ReviewComment, ReviewEvent (..), ReviewId (..), ReviewState (..))
import LarpTools.Forge.Timeline (TimelineEntry)
import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), Login (..), Owner (..), RepoName (..), RepoRef (..), Sha, Tag (..), mkSha, renderSha)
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
    )
import LarpTools.Log (Log)


tests :: TestTree
tests =
    testGroup
        "Effects"
        [ testCase "getPull: found, and missing as NotFound at the same path" $ do
            branch <- fixtureFile "pull-branch.json"
            pull <- decoded decodePull branch
            let world = emptyWorld {pulls = Map.fromList [(repo, [pull])]}
                handler r = pure $ case r.path of
                    ["api", "v1", "repos", "upstream", "game", "pulls", "12"] -> ok branch
                    _ -> missing
                program :: (Pulls :> es) => Eff es (Either ApiFailure PullRequest, Either ApiFailure PullRequest)
                program = (,) <$> getPull repo (ForgeNumber 12) <*> getPull repo (ForgeNumber 13)
            real <- viaServer handler $ \client -> runPullsHttp client program
            real @?= fake world (runPullsFake program)
            fst real @?= Right pull
        , testCase "listPulls: the forge's state and poster filters match the fake's" $ do
            openRaw <- fixtureFile "pull-branch.json"
            mergedRaw <- fixtureFile "pull-import.json"
            open <- decoded decodePull openRaw
            merged <- decoded decodePull mergedRaw
            let world = emptyWorld {pulls = Map.fromList [(repo, [open, merged])]}
                handler r
                    | "poster=author-a" `BS.isInfixOf` r.query && "state=all" `BS.isInfixOf` r.query =
                        pure $ listing [openRaw, mergedRaw]
                    | "poster=" `BS.isInfixOf` r.query = pure $ listing []
                    | "state=open" `BS.isInfixOf` r.query = pure $ listing [openRaw]
                    | "state=closed" `BS.isInfixOf` r.query = pure $ listing [mergedRaw]
                    | otherwise = pure $ listing [openRaw, mergedRaw]
                queries =
                    [PullQuery which Nothing | which <- [OnlyOpen, OnlyClosed, AnyState]]
                        <> [PullQuery AnyState (Just $ Login "author-a"), PullQuery AnyState (Just $ Login "nobody")]
                program :: (Pulls :> es) => Eff es [Either ApiFailure [PullRequest]]
                program = mapM (listPulls repo) queries
            real <- viaServer handler $ \client -> runPullsHttp client program
            real @?= fake world (runPullsFake program)
            real @?= [Right [open], Right [merged], Right [open, merged], Right [open, merged], Right []]
        , testCase "getDiff: the text as sent, and missing as NotFound at the same path" $ do
            let diff = "diff --git a/x b/x\n--- a/x\n+++ b/x\n@@ -1 +1 @@\n-a\n+b\n"
                world = emptyWorld {diffs = Map.fromList [((repo, ForgeNumber 12), diff)]}
                handler r = pure $ case r.path of
                    ["api", "v1", "repos", "upstream", "game", "pulls", "12.diff"] ->
                        responseLBS status200 [("content-type", "text/plain; charset=utf-8")] $
                            LBS.fromStrict $
                                TE.encodeUtf8 diff
                    _ -> missing
                program :: (Pulls :> es) => Eff es [Either ApiFailure T.Text]
                program = mapM (getDiff repo . ForgeNumber) [12, 13]
            real <- viaServer handler $ \client -> runPullsHttp client program
            real @?= fake world (runPullsFake program)
            take 1 real @?= [Right diff]
        , testCase "listReviews, getReview, listReviewComments: the same answers" $ do
            raw <- fixtureFile "reviews.json"
            reviews <- decoded (arrayOf decodeReview) raw
            commentsRaw <- fixtureFile "review-comments.json"
            comments <- decoded (arrayOf decodeReviewComment) commentsRaw
            let world =
                    emptyWorld
                        { reviews = Map.fromList [((repo, ForgeNumber 12), reviews)]
                        , reviewComments = Map.fromList [((repo, ForgeNumber 12, ReviewId 6495), comments)]
                        }
                handler r = pure $ case r.path of
                    ["api", "v1", "repos", "upstream", "game", "pulls", "12", "reviews"] ->
                        jsonReply status200 [("x-total-count", "5")] raw
                    ["api", "v1", "repos", "upstream", "game", "pulls", "12", "reviews", "6496"] ->
                        ok $ Aeson.encode $ (!! 1) <$> (Aeson.decode raw :: Maybe [Value])
                    ["api", "v1", "repos", "upstream", "game", "pulls", "12", "reviews", "6495", "comments"] ->
                        jsonReply status200 [("x-total-count", "2")] commentsRaw
                    ["api", "v1", "repos", "upstream", "game", "pulls", "12", "reviews", "6496", "comments"] ->
                        jsonReply status200 [("x-total-count", "0")] "[]"
                    _ -> missing
                program
                    :: (Reviews :> es)
                    => Eff
                        es
                        ( Either ApiFailure [Review]
                        , [Either ApiFailure Review]
                        , [Either ApiFailure [ReviewComment]]
                        )
                program =
                    (,,)
                        <$> listReviews repo (ForgeNumber 12)
                        <*> mapM (getReview repo (ForgeNumber 12) . ReviewId) [6496, 7000]
                        <*> mapM (listReviewComments repo (ForgeNumber 12) . ReviewId) [6495, 6496, 7000]
            real <- viaServer handler $ \client -> runReviewsHttp client program
            real @?= fake world (runReviewsFake program)
            let (listed, _, inline) = real
            listed @?= Right reviews
            take 1 inline @?= [Right comments]
        , testCase "listUpdatedSince: sends state=all and the time; the fake filters by it" $ do
            raw <- fixtureFile "issues-updated.json"
            threads <- decoded (arrayOf decodeThread) raw
            let world = emptyWorld {threads = Map.fromList [(repo, threads)]}
                handler r
                    | r.path == ["api", "v1", "repos", "upstream", "game", "issues"]
                    , "state=all" `BS.isInfixOf` r.query
                    , "since=2026-12-01T00%3A00%3A00Z" `BS.isInfixOf` r.query =
                        pure $ jsonReply status200 [("x-total-count", "3")] raw
                    | otherwise = pure missing
                program :: (Issues :> es) => Eff es (Either ApiFailure [Thread])
                program = listUpdatedSince repo early
            real <- viaServer handler $ \client -> runIssuesHttp client program
            real @?= fake world (runIssuesFake program)
            length <$> real @?= Right 3
            -- The decoy: a later time leaves them all out on the fake.
            fake world (runIssuesFake $ listUpdatedSince repo late) @?= Right []
        , testCase "listIssueComments: the same comments" $ do
            raw <- fixtureFile "issue-comments.json"
            comments <- decoded (arrayOf decodeIssueComment) raw
            let world = emptyWorld {issueComments = Map.fromList [((repo, ForgeNumber 12), comments)]}
                handler r = pure $ case r.path of
                    ["api", "v1", "repos", "upstream", "game", "issues", "12", "comments"] ->
                        jsonReply status200 [("x-total-count", "2")] raw
                    _ -> missing
                program :: (Issues :> es) => Eff es (Either ApiFailure [IssueComment])
                program = listIssueComments repo (ForgeNumber 12)
            real <- viaServer handler $ \client -> runIssuesHttp client program
            real @?= fake world (runIssuesFake program)
            length <$> real @?= Right 2
        , testCase "getTimeline: sends the time; nulls are skipped as the fake has none" $ do
            raw <- fixtureFile "timeline.json"
            entries <- decoded (arrayOf' decodeTimelineEntry) raw
            let world = emptyWorld {timelines = Map.fromList [((repo, ForgeNumber 12), entries)]}
                handler r
                    | r.path == ["api", "v1", "repos", "upstream", "game", "issues", "12", "timeline"]
                    , "since=2026-12-01T00%3A00%3A00Z" `BS.isInfixOf` r.query =
                        pure $ jsonReply status200 [("x-total-count", "9")] raw
                    | otherwise = pure missing
                program :: (Timeline :> es) => Eff es (Either ApiFailure [TimelineEntry])
                program = getTimeline repo (ForgeNumber 12) early
            real <- viaServer handler $ \client -> runTimelineHttp client program
            real @?= fake world (runTimelineFake program)
            length <$> real @?= Right 8
            fake world (runTimelineFake $ getTimeline repo (ForgeNumber 12) late) @?= Right []
        , testCase "createPendingReview, then submitReview: the same reviews as the fake's" $ do
            stored <- newIORef ("PENDING" :: T.Text, "" :: T.Text)
            let me = Login "me"
                world = emptyWorld {user = Right me}
                commit = either (error . T.unpack) id $ mkSha "4b250ee1167782a43c786007a7c2f1b1d223764e"
                new = NewReview {commit, body = "A body.", comments = []}
                reviewJson (state, submitted) =
                    Aeson.object
                        [ "id" Aeson..= (100 :: Int)
                        , "user" Aeson..= Aeson.object ["login" Aeson..= ("me" :: T.Text)]
                        , "state" Aeson..= state
                        , "body" Aeson..= ("A body." :: T.Text)
                        , "commit_id" Aeson..= renderSha commit
                        , "stale" Aeson..= False
                        , "dismissed" Aeson..= False
                        , "comments_count" Aeson..= (0 :: Int)
                        , "submitted_at" Aeson..= submitted
                        , "html_url" Aeson..= ("https://forge.test/review/100" :: T.Text)
                        ]
                handler r = case (r.method, r.path) of
                    ("POST", ["api", "v1", "repos", "upstream", "game", "pulls", "12", "reviews"]) ->
                        ok . Aeson.encode . reviewJson <$> readIORef stored
                    ("POST", ["api", "v1", "repos", "upstream", "game", "pulls", "12", "reviews", "100"]) -> do
                        writeIORef stored ("APPROVED", "2026-12-08T01:00:00Z")
                        ok . Aeson.encode . reviewJson <$> readIORef stored
                    _ -> pure missing
                program :: (ReviewWrites :> es) => Eff es [Either ApiFailure Review]
                program =
                    sequence
                        [ createPendingReview repo (ForgeNumber 12) new
                        , submitReview repo (ForgeNumber 12) (ReviewId 100) Approve "A body."
                        , submitReview repo (ForgeNumber 12) (ReviewId 101) Approve "A body."
                        ]
            real <- viaServer handler $ \client -> runReviewWritesHttp client program
            real @?= fake world (runReviewWritesFake program)
            map (fmap (.state)) (take 2 real) @?= [Right PendingReview, Right Approved]
        , testCase "getReleaseByTag: found, and missing as NotFound at the same path" $ do
            raw <- fixtureFile "release.json"
            release <- decoded decodeRelease raw
            let world = emptyWorld {releases = Map.fromList [(repo, [release])]}
                handler r = pure $ case r.path of
                    ["api", "v1", "repos", "upstream", "game", "releases", "tags", "v1.3.1-linux-rc.3"] -> ok raw
                    _ -> missing
                program :: (Releases :> es) => Eff es (Either ApiFailure Release, Either ApiFailure Release)
                program =
                    (,)
                        <$> getReleaseByTag repo (Tag "v1.3.1-linux-rc.3")
                        <*> getReleaseByTag repo (Tag "v9")
            real <- viaServer handler $ \client -> runReleasesHttp client program
            real @?= fake world (runReleasesFake program)
            fst real @?= Right release
        , testCase "getLatestRelease: found, and none as NotFound at the same path" $ do
            raw <- fixtureFile "release.json"
            let stableRaw = LBS.fromStrict $ TE.encodeUtf8 $ T.replace "\"prerelease\": true" "\"prerelease\": false" $ TE.decodeUtf8 $ LBS.toStrict raw
            stable <- decoded decodeRelease stableRaw
            let found = emptyWorld {releases = Map.fromList [(repo, [stable])]}
                handler latest r = pure $ case r.path of
                    ["api", "v1", "repos", "upstream", "game", "releases", "latest"] | latest -> ok stableRaw
                    _ -> missing
                program :: (Releases :> es) => Eff es (Either ApiFailure Release)
                program = getLatestRelease repo
            real <- viaServer (handler True) $ \client -> runReleasesHttp client program
            real @?= fake found (runReleasesFake program)
            none <- viaServer (handler False) $ \client -> runReleasesHttp client program
            none @?= fake emptyWorld (runReleasesFake program)
        , testCase "getTagCommit and getBranchCommit: found, and missing as NotFound at the same paths" $ do
            tagRaw <- fixtureFile "tag.json"
            branchRaw <- fixtureFile "branch.json"
            tagSha <- decoded decodeTagCommit tagRaw
            branchSha <- decoded decodeBranchCommit branchRaw
            let world =
                    emptyWorld
                        { tags = Map.fromList [((repo, Tag "t1"), tagSha)]
                        , branches = Map.fromList [((repo, BranchName "play-1"), branchSha)]
                        }
                handler r = pure $ case r.path of
                    ["api", "v1", "repos", "upstream", "game", "tags", "t1"] -> ok tagRaw
                    ["api", "v1", "repos", "upstream", "game", "branches", "play-1"] -> ok branchRaw
                    _ -> missing
                program :: (Refs :> es) => Eff es [Either ApiFailure Sha]
                program =
                    sequence
                        [ getTagCommit repo (Tag "t1")
                        , getTagCommit repo (Tag "t2")
                        , getBranchCommit repo (BranchName "play-1")
                        , getBranchCommit repo (BranchName "play-2")
                        ]
            real <- viaServer handler $ \client -> runRefsHttp client program
            real @?= fake world (runRefsFake program)
            rights real @?= [tagSha, branchSha]
        , testCase "deleteAsset and editRelease send DELETE and PATCH to the release's paths, title and body only" $ do
            raw <- fixtureFile "release.json"
            seen <- newIORef []
            let handler r = do
                    modifyIORef seen (r :)
                    pure $ case r.method of
                        "DELETE" -> responseLBS status204 [] ""
                        _ -> ok raw
            (deleted, edited) <-
                viaServer handler $ \client ->
                    runReleaseWritesHttp client $
                        (,) <$> deleteAsset repo (ReleaseId 61) (AssetId 2) <*> editRelease repo (ReleaseId 61) ReleaseEdit {title = "T", body = "B"}
            deleted @?= Right ()
            (.releaseId) <$> edited @?= Right (ReleaseId 61)
            requests <- reverse <$> readIORef seen
            [(r.method, r.path) | r <- requests]
                @?= [ ("DELETE", ["api", "v1", "repos", "upstream", "game", "releases", "61", "assets", "2"])
                    , ("PATCH", ["api", "v1", "repos", "upstream", "game", "releases", "61"])
                    ]
            [eitherDecode r.body | r <- requests, r.method == "PATCH"] @?= [Right $ Aeson.object ["name" Aeson..= ("T" :: T.Text), "body" Aeson..= ("B" :: T.Text)]]
        ]
  where
    repo = RepoRef (Owner "upstream") (RepoName "game")
    early = UTCTime (fromGregorian 2026 12 1) 0
    late = UTCTime (fromGregorian 2027 1 1) 0


-- | A program's result through the real interpreter on a local server.
viaServer
    :: (Recorded -> IO Response)
    -> (Client -> Eff '[Log, IOE] a)
    -> IO a
viaServer handler program =
    withFixture handler $ \port _ -> do
        client <- testClient port Nothing
        fst <$> runEff (runLogCollect $ program client)


-- | A program's result on the fakes.
fake :: World -> Eff '[State World, State [FakeCall]] a -> a
fake world program =
    let (a, _, _) = runPureEff $ runFake world program
     in a


ok :: LBS.ByteString -> Response
ok = jsonReply status200 []


missing :: Response
missing = jsonReply status404 [] "{\"message\":\"not found\"}"


-- | A one-page listing of raw objects.
listing :: [LBS.ByteString] -> Response
listing raws =
    jsonReply status200 [("x-total-count", BC.pack $ show $ length raws)] $
        "[" <> LBS.intercalate "," raws <> "]"


decoded :: (Value -> Parser a) -> LBS.ByteString -> IO a
decoded decode raw = do
    value <- assertRight $ eitherDecode raw
    assertRight $ parseEither decode value


-- | Every entry of an array.
arrayOf :: (Value -> Parser a) -> Value -> Parser [a]
arrayOf decode = Aeson.withArray "array" $ traverse decode . toList


-- | Every non-null entry of an array, as a listing reads it.
arrayOf' :: (Value -> Parser a) -> Value -> Parser [a]
arrayOf' decode = Aeson.withArray "array" $ traverse decode . filter (/= Aeson.Null) . toList
