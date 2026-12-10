{- | In-memory interpreters for every effect: a 'World' the test builds,
answered the way the forge answers (a missing object is 'NotFound' at the
same path the real interpreter would ask). The world lives in a state
effect, so what a program writes it can read back, and every call is
logged as a typed 'FakeCall'. A 'World' with 'blockedBy' set fails every
API call with that failure, as a challenged host does.
-}
module LarpTools.Fake
    ( World (..)
    , emptyWorld
    , FakeCall (..)
    , FakeForge
    , runFake
    , runPullsFake
    , runReviewsFake
    , runIssuesFake
    , runTimelineFake
    , runReviewWritesFake
    , WriteQuirk (..)
    , runReleasesFake
    , runServerFake
    , runGitFake
    , runLogCollect
    ) where

import Data.Map.Strict (Map)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret_, reinterpret_)
import Effectful.State.Static.Local (State, get, modify, runState)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Forge.Effect.Issues (Issues (..))
import LarpTools.Forge.Effect.Pulls (Pulls (..))
import LarpTools.Forge.Effect.Releases (Releases (..))
import LarpTools.Forge.Effect.ReviewWrites (ReviewWrites (..))
import LarpTools.Forge.Effect.Reviews (Reviews (..))
import LarpTools.Forge.Effect.Server (Server (..))
import LarpTools.Forge.Effect.Timeline (Timeline (..))
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Issue (IssueComment, Thread (..))
import LarpTools.Forge.Pull (BranchHead (..), Head (..), PrState (..), PullFilter (..), PullQuery (..), PullRequest (..))
import LarpTools.Forge.Release (Release (..))
import LarpTools.Forge.Review
    ( InlineComment (..)
    , NewReview (..)
    , PostedLine (..)
    , Review (..)
    , ReviewComment (..)
    , ReviewCommentId (..)
    , ReviewEvent
    , ReviewId (..)
    , ReviewState (..)
    , Reviewer (..)
    , eventState
    )
import LarpTools.Forge.Timeline (TimelineEntry (..))
import LarpTools.Forge.Types
    ( ForgeNumber (..)
    , Login
    , RepoRef
    , ServerVersion
    , Sha
    , Tag (..)
    , apiPath
    , repoSegments
    )
import LarpTools.Git (Git (..), GitFailure (..))
import LarpTools.Log (Log (..), LogEvent)
import LarpTools.Review.Diff (Side (..), positionExtraLines, positionLine, positionPath, positionSide)


-- | What the fake forge and git remotes hold.
data World = World
    { pulls :: Map RepoRef [PullRequest]
    , diffs :: Map (RepoRef, ForgeNumber) Text
    , reviews :: Map (RepoRef, ForgeNumber) [Review]
    , reviewComments :: Map (RepoRef, ForgeNumber, ReviewId) [ReviewComment]
    , threads :: Map RepoRef [Thread]
    , issueComments :: Map (RepoRef, ForgeNumber) [IssueComment]
    , timelines :: Map (RepoRef, ForgeNumber) [TimelineEntry]
    , releases :: Map RepoRef [Release]
    , version :: Either ApiFailure ServerVersion
    , user :: Either ApiFailure Login
    , remoteHeads :: Map Text Sha
    -- ^ By clone URL; a URL not here fails as git does for a missing repo.
    , blockedBy :: Maybe ApiFailure
    , failOn :: FakeCall -> Maybe ApiFailure
    -- ^ One kind of call failing while the rest answer.
    , quirks :: [WriteQuirk]
    }


-- | Ways the fake forge's writes go wrong, for read-back tests.
data WriteQuirk
    = -- | A created review stores this body instead.
      StoreBodyAs Text
    | -- | The created review's comment number N (from 1) lands a line lower.
      ShiftComment Int
    | -- | A submitted review ends in this state.
      SubmitAs ReviewState
    | -- | After this many pull request reads, the head moves to the commit.
      MoveHeadAfterReads Int Sha
    | -- | Every write fails so.
      WritesFail ApiFailure
    deriving stock (Eq, Show)


-- | No objects, a server that answers @/version@ and @/user@ with 404.
emptyWorld :: World
emptyWorld =
    World
        { pulls = Map.empty
        , diffs = Map.empty
        , reviews = Map.empty
        , reviewComments = Map.empty
        , threads = Map.empty
        , issueComments = Map.empty
        , timelines = Map.empty
        , releases = Map.empty
        , version = Left $ NotFound $ apiPath ["version"]
        , user = Left $ NotFound $ apiPath ["user"]
        , remoteHeads = Map.empty
        , blockedBy = Nothing
        , failOn = const Nothing
        , quirks = []
        }


-- | Which operation the code under test asked for, in order.
data FakeCall
    = AskedVersion
    | AskedUser
    | ListedPulls RepoRef PullQuery
    | GotPull ForgeNumber
    | GotDiff ForgeNumber
    | ListedReviews ForgeNumber
    | GotReview ForgeNumber ReviewId
    | ListedReviewComments ForgeNumber ReviewId
    | ListedUpdated UTCTime
    | ListedIssueComments ForgeNumber
    | GotTimeline ForgeNumber UTCTime
    | GotRelease Tag
    | ListedReleases
    | CreatedReview ForgeNumber NewReview
    | SubmittedReview ForgeNumber ReviewId ReviewEvent
    deriving stock (Eq, Show)


-- | The state every fake shares: the world and the calls so far (newest
-- first).
type FakeForge es = (State World :> es, State [FakeCall] :> es)


-- | Run fakes over a world; returns the result, the world as the program
-- left it, and the calls in order.
runFake :: World -> Eff (State World : State [FakeCall] : es) a -> Eff es (a, World, [FakeCall])
runFake world program = do
    ((a, world'), calls) <- runState [] $ runState world program
    pure (a, world', reverse calls)


-- | Answer from the world; a 'MoveHeadAfterReads' quirk moves the head
-- once the pull request has been read that often.
runPullsFake :: (FakeForge es) => Eff (Pulls : es) a -> Eff es a
runPullsFake = interpret_ $ \case
    GetPull repo number -> do
        result <- answer (GotPull number) $ \world ->
            case filter ((== number) . (.number)) (inRepo repo world) of
                pull : _ -> Right pull
                [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["pulls", numberText number]
        calls :: [FakeCall] <- get
        world :: World <- get
        let timesRead = length [() | GotPull n <- calls, n == number]
        sequence_
            [ modify $ \w -> w {pulls = Map.adjust (map $ moveHead number sha) repo w.pulls}
            | MoveHeadAfterReads after sha <- world.quirks
            , after == timesRead
            ]
        pure result
    ListPulls repo query -> answer (ListedPulls repo query) $ \world ->
        Right $ filter (matches query) $ inRepo repo world
    GetDiff repo number -> answer (GotDiff number) $ \world ->
        maybe (Left $ NotFound $ apiPath $ repoSegments repo <> ["pulls", numberText number <> ".diff"]) Right $
            Map.lookup (repo, number) world.diffs
  where
    inRepo repo world = Map.findWithDefault [] repo world.pulls
    matches query pull =
        stateMatches query.state pull.state && maybe True (== pull.author) query.poster
    stateMatches = \case
        OnlyOpen -> (== Open)
        OnlyClosed -> (/= Open)
        AnyState -> const True


-- | Answer from the world. A review that is not on the pull request is
-- 'NotFound', for itself and for its comments.
runReviewsFake :: (FakeForge es) => Eff (Reviews : es) a -> Eff es a
runReviewsFake = interpret_ $ \case
    ListReviews repo number -> answer (ListedReviews number) $ \world ->
        Right $ Map.findWithDefault [] (repo, number) world.reviews
    GetReview repo number review -> answer (GotReview number review) $ \world ->
        case filter ((== review) . (.reviewId)) (Map.findWithDefault [] (repo, number) world.reviews) of
            found : _ -> Right found
            [] -> Left $ NotFound $ reviewPath repo number review []
    ListReviewComments repo number review -> answer (ListedReviewComments number review) $ \world ->
        if any ((== review) . (.reviewId)) (Map.findWithDefault [] (repo, number) world.reviews)
            then Right $ Map.findWithDefault [] (repo, number, review) world.reviewComments
            else Left $ NotFound $ reviewPath repo number review ["comments"]
  where
    reviewPath repo number review rest =
        apiPath $
            repoSegments repo
                <> ["pulls", numberText number, "reviews", T.pack $ show review.unReviewId]
                <> rest


-- | Write to the world as the forge does: a new pending review (or, as
-- Forgejo does, the comments added to our pending review if there is
-- one), and submitting a pending review with an event. The quirks make
-- what is stored differ from what was sent.
runReviewWritesFake :: (FakeForge es) => Eff (ReviewWrites : es) a -> Eff es a
runReviewWritesFake = interpret_ $ \case
    CreatePendingReview repo number new -> do
        modify (CreatedReview number new :)
        world :: World <- get
        case (writeFailure world, world.user) of
            (Just failure, _) -> pure $ Left failure
            (_, Left failure) -> pure $ Left failure
            (Nothing, Right me) -> do
                let existing = Map.findWithDefault [] (repo, number) world.reviews
                    ours = [r | r <- existing, r.reviewer == ByUser me, r.state == PendingReview]
                    rid = case ours of
                        r : _ -> r.reviewId
                        [] -> ReviewId $ 1 + maximum (99 : [i | r <- concat (Map.elems world.reviews), let ReviewId i = r.reviewId])
                    body = last $ new.body : [b | StoreBodyAs b <- world.quirks]
                    review =
                        Review
                            { reviewId = rid
                            , reviewer = ByUser me
                            , state = PendingReview
                            , commit = Just new.commit
                            , stale = False
                            , dismissed = False
                            , submittedAt = Nothing
                            , body
                            , codeComments = fromIntegral $ length new.comments
                            , url = "https://forge.test/review/" <> T.pack (show rid.unReviewId)
                            }
                    comments =
                        [ ReviewComment
                            { commentId = ReviewCommentId $ 1000 + fromIntegral i
                            , review = rid
                            , author = me
                            , body = c.body
                            , path = positionPath c.at
                            , line = shifted i $ case positionSide c.at of
                                NewSide -> OnNewLine $ positionLine c.at
                                OldSide -> OnOldLine $ positionLine c.at
                            , extraLines = positionExtraLines c.at
                            , createdAt = UTCTime (fromGregorian 2026 12 8) 0
                            , url = "https://forge.test/rc/" <> T.pack (show i)
                            }
                        | (i, c) <- zip [1 :: Int ..] new.comments
                        ]
                    shifted i line
                        | ShiftComment i `elem` world.quirks = case line of
                            OnNewLine l -> OnNewLine (l + 1)
                            OnOldLine l -> OnOldLine (l + 1)
                        | otherwise = line
                modify $ \w ->
                    w
                        { reviews = Map.insert (repo, number) (filter ((/= rid) . (.reviewId)) existing <> [review]) w.reviews
                        , reviewComments = Map.insertWith (flip (<>)) (repo, number, rid) comments w.reviewComments
                        }
                pure $ Right review
    SubmitReview repo number rid event body -> do
        modify (SubmittedReview number rid event :)
        world :: World <- get
        let existing = Map.findWithDefault [] (repo, number) world.reviews
        case (writeFailure world, filter ((== rid) . (.reviewId)) existing) of
            (Just failure, _) -> pure $ Left failure
            (_, [r])
                | r.state == PendingReview -> do
                    let submitted =
                            r
                                { state = last $ eventState event : [s | SubmitAs s <- world.quirks]
                                , body
                                , submittedAt = Just $ UTCTime (fromGregorian 2026 12 8) 3600
                                }
                    modify $ \w -> w {reviews = Map.insert (repo, number) (map (\x -> if x.reviewId == rid then submitted else x) existing) w.reviews}
                    pure $ Right submitted
                | otherwise -> pure $ Left $ Rejected (reviewsPath repo number rid) 422 "only a pending review can be submitted"
            _ -> pure $ Left $ NotFound $ reviewsPath repo number rid
  where
    writeFailure world = case world.blockedBy of
        Just b -> Just b
        Nothing -> listToMaybe [f | WritesFail f <- world.quirks]
    reviewsPath repo number rid =
        apiPath $ repoSegments repo <> ["pulls", numberText number, "reviews", T.pack $ show rid.unReviewId]


-- | A pull request's head moved to a commit.
moveHead :: ForgeNumber -> Sha -> PullRequest -> PullRequest
moveHead number sha pull
    | pull.number /= number = pull
    | otherwise = case pull.head of
        FromBranch b -> pull {head = FromBranch b {sha}}
        FrozenImport _ -> pull {head = FrozenImport sha}
        HeadRepoGone branch _ -> pull {head = HeadRepoGone branch sha}


-- | Answer from the world: threads updated at or after the time.
runIssuesFake :: (FakeForge es) => Eff (Issues : es) a -> Eff es a
runIssuesFake = interpret_ $ \case
    ListUpdatedSince repo since -> answer (ListedUpdated since) $ \world ->
        Right $ filter ((>= since) . (.updatedAt)) $ Map.findWithDefault [] repo world.threads
    ListIssueComments repo number -> answer (ListedIssueComments number) $ \world ->
        Right $ Map.findWithDefault [] (repo, number) world.issueComments


-- | Answer from the world: entries made at or after the time.
runTimelineFake :: (FakeForge es) => Eff (Timeline : es) a -> Eff es a
runTimelineFake = interpret_ $ \case
    GetTimeline repo number since -> answer (GotTimeline number since) $ \world ->
        Right $ filter ((>= since) . (.at)) $ Map.findWithDefault [] (repo, number) world.timelines


-- | Answer from the world.
runReleasesFake :: (FakeForge es) => Eff (Releases : es) a -> Eff es a
runReleasesFake = interpret_ $ \case
    GetReleaseByTag repo tag -> answer (GotRelease tag) $ \world ->
        case filter ((== tag) . (.tag)) (inRepo repo world) of
            release : _ -> Right release
            [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["releases", "tags", tag.unTag]
    ListReleases repo -> answer ListedReleases $ Right . inRepo repo
  where
    inRepo repo world = Map.findWithDefault [] repo world.releases


-- | Answer from the world.
runServerFake :: (FakeForge es) => Eff (Server : es) a -> Eff es a
runServerFake = interpret_ $ \case
    GetServerVersion -> answer AskedVersion (.version)
    GetCurrentUser -> answer AskedUser (.user)


-- | Answer from the world's remote heads.
runGitFake :: (State World :> es) => Eff (Git : es) a -> Eff es a
runGitFake = interpret_ $ \case
    RemoteHead url -> do
        world :: World <- get
        pure $ case Map.lookup url world.remoteHeads of
            Just sha -> Right sha
            Nothing -> Left $ GitFailed 128 $ "fatal: repository '" <> url <> "' not found"


-- | Keep every event, in order, and return them with the result.
runLogCollect :: Eff (Log : es) a -> Eff es (a, [LogEvent])
runLogCollect =
    fmap (fmap reverse) . reinterpret_ (runState []) (\(Emit event) -> modify (event :))


-- | Log the call, then answer from the world unless it is blocked or
-- that call fails.
answer :: (FakeForge es) => FakeCall -> (World -> Either ApiFailure a) -> Eff es (Either ApiFailure a)
answer call reply = do
    modify (call :)
    world :: World <- get
    pure $ maybe (maybe (reply world) Left $ world.failOn call) Left world.blockedBy


numberText :: ForgeNumber -> Text
numberText = T.pack . show . (.unForgeNumber)
