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
    , runReleasesFake
    , runServerFake
    , runGitFake
    , runLogCollect
    ) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Time (UTCTime)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret_, reinterpret_)
import Effectful.State.Static.Local (State, get, modify, runState)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Forge.Effect.Issues (Issues (..))
import LarpTools.Forge.Effect.Pulls (Pulls (..))
import LarpTools.Forge.Effect.Releases (Releases (..))
import LarpTools.Forge.Effect.Reviews (Reviews (..))
import LarpTools.Forge.Effect.Server (Server (..))
import LarpTools.Forge.Effect.Timeline (Timeline (..))
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Issue (IssueComment, Thread (..))
import LarpTools.Forge.Pull (PrState (..), PullFilter (..), PullQuery (..), PullRequest (..))
import LarpTools.Forge.Release (Release (..))
import LarpTools.Forge.Review (Review (..), ReviewComment, ReviewId (..))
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
    }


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


-- | Answer from the world.
runPullsFake :: (FakeForge es) => Eff (Pulls : es) a -> Eff es a
runPullsFake = interpret_ $ \case
    GetPull repo number -> answer (GotPull number) $ \world ->
        case filter ((== number) . (.number)) (inRepo repo world) of
            pull : _ -> Right pull
            [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["pulls", numberText number]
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


-- | Log the call, then answer from the world unless it is blocked.
answer :: (FakeForge es) => FakeCall -> (World -> Either ApiFailure a) -> Eff es (Either ApiFailure a)
answer call reply = do
    modify (call :)
    world :: World <- get
    pure $ maybe (reply world) Left world.blockedBy


numberText :: ForgeNumber -> Text
numberText = T.pack . show . (.unForgeNumber)
