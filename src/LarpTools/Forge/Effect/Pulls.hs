{-# LANGUAGE TypeFamilies #-}

{- | Reading pull requests. A function whose effects include 'Pulls' and no
write effect can only read them.
-}
module LarpTools.Forge.Effect.Pulls
    ( Pulls (..)
    , getPull
    , listPulls
    , getDiff
    , getReadiness
    , runPullsHttp
    , runPullsForgejo
    , runPullsGitHub
    , searchQuery
    ) where

import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Aeson (object, (.=))
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Ord (Down (..))
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Forge.Effect.Internal (numberText)
import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, clientForge, getOne, getPages, getSearchPages, getText, postGraphQL)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Pull (BranchHead (..), Head (..), PrState (..), PullFilter (..), PullQuery (..), PullRequest (..), Readiness)
import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), Login (..), Owner (..), RepoName (..), RepoRef (..), apiPath, renderRepoRef, repoSegments)
import LarpTools.Forge.Wire (decodePull)
import LarpTools.Log (Log)

import LarpTools.Forge.Wire.GitHub qualified as GitHub


-- | The pull request operations.
data Pulls :: Effect where
    GetPull :: RepoRef -> ForgeNumber -> Pulls m (Either ApiFailure PullRequest)
    ListPulls :: RepoRef -> PullQuery -> Pulls m (Either ApiFailure [PullRequest])
    GetDiff :: RepoRef -> ForgeNumber -> Pulls m (Either ApiFailure Text)
    GetReadiness :: RepoRef -> [ForgeNumber] -> Pulls m (Either ApiFailure (Maybe (Map ForgeNumber Readiness)))


type instance DispatchOf Pulls = Dynamic


-- | One pull request by number.
getPull :: (Pulls :> es) => RepoRef -> ForgeNumber -> Eff es (Either ApiFailure PullRequest)
getPull repo number = send $ GetPull repo number


-- | Every pull request the query matches, newest first. A head-branch
-- filter matches the name in any repository, imports included.
listPulls :: (Pulls :> es) => RepoRef -> PullQuery -> Eff es (Either ApiFailure [PullRequest])
listPulls repo query = send $ ListPulls repo query


-- | A pull request's diff at its current head, as @git diff@ prints it.
getDiff :: (Pulls :> es) => RepoRef -> ForgeNumber -> Eff es (Either ApiFailure Text)
getDiff repo number = send $ GetDiff repo number


-- | The pull requests' 'Readiness', by number, read in one request;
-- 'Nothing' on a forge that has no such reading (Forgejo), with nothing
-- asked.
getReadiness :: (Pulls :> es) => RepoRef -> [ForgeNumber] -> Eff es (Either ApiFailure (Maybe (Map ForgeNumber Readiness)))
getReadiness repo numbers = send $ GetReadiness repo numbers


-- | Answer from the client's forge.
runPullsHttp :: (IOE :> es, Log :> es) => Client -> Eff (Pulls : es) a -> Eff es a
runPullsHttp client = case clientForge client of
    Forgejo -> runPullsForgejo client
    GitHub -> runPullsGitHub client


-- | Answer from a Forgejo host.
runPullsForgejo :: (IOE :> es, Log :> es) => Client -> Eff (Pulls : es) a -> Eff es a
runPullsForgejo client = interpret_ $ \case
    GetPull repo number ->
        getOne client (apiPath $ repoSegments repo <> ["pulls", numberText number]) [] decodePull
    ListPulls repo query ->
        getPages
            client
            (apiPath $ repoSegments repo <> ["pulls"])
            ( ("state", stateParam query.state)
                : [("poster", p.unLogin) | Just p <- [query.poster]]
                    <> [("head", b.unBranchName) | Just b <- [query.headBranch]]
            )
            decodePull
    GetDiff repo number ->
        getText client (apiPath $ repoSegments repo <> ["pulls", numberText number <> ".diff"]) Nothing
    GetReadiness _ _ -> pure $ Right Nothing


-- | Answer from GitHub. A listing filtered by poster or head branch is a
-- search (the pulls listing filters neither: its @head@ needs the
-- owner), each match then read whole (a search item is an issue, and a
-- read carries @mergeable@) and kept only when it matches exactly (the
-- search's @head:@ matches names by their words); newest first, as the
-- listing. The diff is the pull request asked for as
-- @application/vnd.github.diff@. Readiness is one GraphQL query, a
-- @pullRequest@ per number (REST has no review decision); none asked for
-- no numbers.
runPullsGitHub :: (IOE :> es, Log :> es) => Client -> Eff (Pulls : es) a -> Eff es a
runPullsGitHub client = interpret_ $ \case
    GetPull repo number -> getOne client (pullPath repo number) [] GitHub.decodePull
    ListPulls repo query
        | Nothing <- query.poster
        , Nothing <- query.headBranch ->
            getPages client (apiPath $ repoSegments repo <> ["pulls"]) [("state", stateParam query.state)] GitHub.decodePull
        | otherwise -> runExceptT $ do
            numbers <- ExceptT $ getSearchPages client (apiPath ["search", "issues"]) [("q", searchQuery repo query)] GitHub.decodeSearchNumber
            pulls <- mapM (\n -> ExceptT $ getOne client (pullPath repo n) [] GitHub.decodePull) numbers
            pure $ sortOn (Down . (.number)) $ filter (matches query) pulls
    GetDiff repo number -> getText client (pullPath repo number) (Just "application/vnd.github.diff")
    GetReadiness _ [] -> pure $ Right $ Just Map.empty
    GetReadiness repo numbers ->
        fmap Just
            <$> postGraphQL
                client
                (GitHub.readinessQuery numbers)
                (object ["owner" .= repo.owner.unOwner, "name" .= repo.name.unRepoName])
                (GitHub.decodeReadiness numbers)
  where
    pullPath repo number = apiPath $ repoSegments repo <> ["pulls", numberText number]


-- | GitHub's search for a pull request listing's filters: the
-- repository, pull requests only, the state, the author, the head
-- branch's name.
searchQuery :: RepoRef -> PullQuery -> Text
searchQuery repo query =
    T.unwords $
        ["repo:" <> renderRepoRef repo, "is:pr"]
            <> case query.state of
                OnlyOpen -> ["is:open"]
                OnlyClosed -> ["is:closed"]
                AnyState -> []
            <> ["author:" <> p.unLogin | Just p <- [query.poster]]
            <> ["head:" <> b.unBranchName | Just b <- [query.headBranch]]


-- | Whether a pull request matches the query's filters exactly.
matches :: PullQuery -> PullRequest -> Bool
matches query p = stateOk && posterOk && headOk
  where
    stateOk = case query.state of
        OnlyOpen -> p.state == Open
        OnlyClosed -> p.state /= Open
        AnyState -> True
    posterOk = maybe True (== p.author) query.poster
    headOk = maybe True (\b -> headBranchOf p.head == Just b) query.headBranch
    headBranchOf = \case
        FromBranch h -> Just h.branch
        HeadRepoGone b _ -> Just b
        FrozenImport _ -> Nothing


stateParam :: PullFilter -> Text
stateParam = \case
    OnlyOpen -> "open"
    OnlyClosed -> "closed"
    AnyState -> "all"
