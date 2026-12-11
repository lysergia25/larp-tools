{-# LANGUAGE TypeFamilies #-}

{- | Reading pull requests. A function whose effects include 'Pulls' and no
write effect can only read them.
-}
module LarpTools.Forge.Effect.Pulls
    ( Pulls (..)
    , getPull
    , listPulls
    , getDiff
    , runPullsHttp
    ) where

import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, getOne, getPages, getText)
import LarpTools.Forge.Pull (PullFilter (..), PullQuery (..), PullRequest)
import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), Login (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodePull)
import LarpTools.Log (Log)


-- | The pull request operations.
data Pulls :: Effect where
    GetPull :: RepoRef -> ForgeNumber -> Pulls m (Either ApiFailure PullRequest)
    ListPulls :: RepoRef -> PullQuery -> Pulls m (Either ApiFailure [PullRequest])
    GetDiff :: RepoRef -> ForgeNumber -> Pulls m (Either ApiFailure Text)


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


-- | Answer from the forge.
runPullsHttp :: (IOE :> es, Log :> es) => Client -> Eff (Pulls : es) a -> Eff es a
runPullsHttp client = interpret_ $ \case
    GetPull repo number ->
        getOne client (apiPath $ repoSegments repo <> ["pulls", T.pack $ show number.unForgeNumber]) [] decodePull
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
        getText client (apiPath $ repoSegments repo <> ["pulls", T.pack (show number.unForgeNumber) <> ".diff"]) Nothing
  where
    stateParam = \case
        OnlyOpen -> "open"
        OnlyClosed -> "closed"
        AnyState -> "all"
