{-# LANGUAGE TypeFamilies #-}

{- | Reading pull requests. A function whose effects include 'Pulls' and no
write effect can only read them.
-}
module LarpTools.Forge.Effect.Pulls
    ( Pulls (..)
    , getPull
    , listPulls
    , runPullsHttp
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, getOne, getPages)
import LarpTools.Forge.Pull (PullFilter (..), PullRequest)
import LarpTools.Forge.Types (ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodePull)
import LarpTools.Log (Log)


-- | The pull request operations.
data Pulls :: Effect where
    GetPull :: RepoRef -> ForgeNumber -> Pulls m (Either ApiFailure PullRequest)
    ListPulls :: RepoRef -> PullFilter -> Pulls m (Either ApiFailure [PullRequest])


type instance DispatchOf Pulls = Dynamic


-- | One pull request by number.
getPull :: (Pulls :> es) => RepoRef -> ForgeNumber -> Eff es (Either ApiFailure PullRequest)
getPull repo number = send $ GetPull repo number


-- | Every pull request in a state, newest first.
listPulls :: (Pulls :> es) => RepoRef -> PullFilter -> Eff es (Either ApiFailure [PullRequest])
listPulls repo which = send $ ListPulls repo which


-- | Answer from the forge.
runPullsHttp :: (IOE :> es, Log :> es) => Client -> Eff (Pulls : es) a -> Eff es a
runPullsHttp client = interpret_ $ \case
    GetPull repo number ->
        getOne client (apiPath $ repoSegments repo <> ["pulls", T.pack $ show number.unForgeNumber]) [] decodePull
    ListPulls repo which ->
        getPages client (apiPath $ repoSegments repo <> ["pulls"]) [("state", stateParam which)] decodePull
  where
    stateParam = \case
        OnlyOpen -> "open"
        OnlyClosed -> "closed"
        AnyState -> "all"
