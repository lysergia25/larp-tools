{- | In-memory interpreters for every effect: a 'World' the test builds,
answered the way the forge answers (a missing object is 'NotFound' at the
same path the real interpreter would ask). A 'World' with 'blockedBy' set
fails every API call with that failure, as a challenged host does.
-}
module LarpTools.Fake
    ( World (..)
    , emptyWorld
    , ServerCall (..)
    , runPullsFake
    , runReviewsFake
    , runReleasesFake
    , runServerFake
    , runGitFake
    , runLogCollect
    ) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Effectful (Eff)
import Effectful.Dispatch.Dynamic (interpret_, reinterpret_)
import Effectful.State.Static.Local (modify, runState)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Forge.Effect.Pulls (Pulls (..))
import LarpTools.Forge.Effect.Releases (Releases (..))
import LarpTools.Forge.Effect.Reviews (Reviews (..))
import LarpTools.Forge.Effect.Server (Server (..))
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Pull (PrState (..), PullFilter (..), PullRequest (..))
import LarpTools.Forge.Release (Release (..))
import LarpTools.Forge.Review (Review)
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
    , reviews :: Map (RepoRef, ForgeNumber) [Review]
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
        , reviews = Map.empty
        , releases = Map.empty
        , version = Left $ NotFound $ apiPath ["version"]
        , user = Left $ NotFound $ apiPath ["user"]
        , remoteHeads = Map.empty
        , blockedBy = Nothing
        }


-- | Which server operation a test's code asked for.
data ServerCall
    = AskedVersion
    | AskedUser
    deriving stock (Eq, Show)


-- | Answer from the world.
runPullsFake :: World -> Eff (Pulls : es) a -> Eff es a
runPullsFake world = interpret_ $ \case
    GetPull repo number -> pure $ guarded world $ case filter ((== number) . (.number)) (inRepo repo) of
        pull : _ -> Right pull
        [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["pulls", numberText number]
    ListPulls repo which -> pure $ guarded world $ Right $ filter (matches which . (.state)) $ inRepo repo
  where
    inRepo repo = Map.findWithDefault [] repo world.pulls
    matches = \case
        OnlyOpen -> (== Open)
        OnlyClosed -> (/= Open)
        AnyState -> const True


-- | Answer from the world; a pull request with no reviews has an empty list.
runReviewsFake :: World -> Eff (Reviews : es) a -> Eff es a
runReviewsFake world = interpret_ $ \case
    ListReviews repo number ->
        pure $ guarded world $ Right $ Map.findWithDefault [] (repo, number) world.reviews


-- | Answer from the world.
runReleasesFake :: World -> Eff (Releases : es) a -> Eff es a
runReleasesFake world = interpret_ $ \case
    GetReleaseByTag repo tag -> pure $ guarded world $ case filter ((== tag) . (.tag)) (inRepo repo) of
        release : _ -> Right release
        [] -> Left $ NotFound $ apiPath $ repoSegments repo <> ["releases", "tags", tag.unTag]
    ListReleases repo -> pure $ guarded world $ Right $ inRepo repo
  where
    inRepo repo = Map.findWithDefault [] repo world.releases


-- | Answer from the world, and return the calls made, in order.
runServerFake :: World -> Eff (Server : es) a -> Eff es (a, [ServerCall])
runServerFake world =
    fmap (fmap reverse)
        . reinterpret_
            (runState [])
            ( \case
                GetServerVersion -> do
                    modify (AskedVersion :)
                    pure $ guarded world world.version
                GetCurrentUser -> do
                    modify (AskedUser :)
                    pure $ guarded world world.user
            )


-- | Answer from the world's remote heads.
runGitFake :: World -> Eff (Git : es) a -> Eff es a
runGitFake world = interpret_ $ \case
    RemoteHead url -> pure $ case Map.lookup url world.remoteHeads of
        Just sha -> Right sha
        Nothing -> Left $ GitFailed 128 $ "fatal: repository '" <> url <> "' not found"


-- | Keep every event, in order, and return them with the result.
runLogCollect :: Eff (Log : es) a -> Eff es (a, [LogEvent])
runLogCollect =
    fmap (fmap reverse) . reinterpret_ (runState []) (\(Emit event) -> modify (event :))


-- | A blocked world fails every call.
guarded :: World -> Either ApiFailure a -> Either ApiFailure a
guarded world answer = maybe answer Left world.blockedBy


numberText :: ForgeNumber -> Text
numberText = T.pack . show . (.unForgeNumber)
