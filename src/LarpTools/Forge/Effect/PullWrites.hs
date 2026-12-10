{-# LANGUAGE TypeFamilies #-}

{- | Writing pull requests: open one from a branch of the fork, and change
a title (how a draft becomes ready). A function without this effect
cannot open or edit a pull request. Neither is retried
("LarpTools.Forge.Http").
-}
module LarpTools.Forge.Effect.PullWrites
    ( PullWrites (..)
    , createPull
    , editPullTitle
    , runPullWritesHttp
    , runPullWritesRefused
    ) where

import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, patchOne, postOne)
import LarpTools.Forge.Pull (NewPull, PullRequest)
import LarpTools.Forge.Types (ApiPath, ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodePull, encodeNewPull, encodeTitleEdit)
import LarpTools.Log (Log)


-- | The pull request writes.
data PullWrites :: Effect where
    CreatePull :: RepoRef -> NewPull -> PullWrites m (Either ApiFailure PullRequest)
    EditPullTitle :: RepoRef -> ForgeNumber -> Text -> PullWrites m (Either ApiFailure PullRequest)


type instance DispatchOf PullWrites = Dynamic


-- | Open a pull request into the repository (the upstream). The forge
-- refuses (409) when an open one from the same head into the same base
-- exists.
createPull :: (PullWrites :> es) => RepoRef -> NewPull -> Eff es (Either ApiFailure PullRequest)
createPull repo new = send $ CreatePull repo new


-- | Replace a pull request's title, nothing else. The title must not be
-- empty: the forge ignores an empty one without an error.
editPullTitle :: (PullWrites :> es) => RepoRef -> ForgeNumber -> Text -> Eff es (Either ApiFailure PullRequest)
editPullTitle repo number title = send $ EditPullTitle repo number title


-- | Write to the forge.
runPullWritesHttp :: (IOE :> es, Log :> es) => Client -> Eff (PullWrites : es) a -> Eff es a
runPullWritesHttp client = interpret_ $ \case
    CreatePull repo new -> postOne client (pullsPath repo []) (encodeNewPull new) decodePull
    EditPullTitle repo number title -> patchOne client (pullsPath repo [numberText number]) (encodeTitleEdit title) decodePull


-- | Send nothing: every write fails as forbidden. A dry run runs with
-- this, so it cannot write even if the command tried to.
runPullWritesRefused :: Eff (PullWrites : es) a -> Eff es a
runPullWritesRefused = interpret_ $ \case
    CreatePull repo _ -> pure $ Left $ refused $ pullsPath repo []
    EditPullTitle repo number _ -> pure $ Left $ refused $ pullsPath repo [numberText number]
  where
    refused path = Forbidden path "dry run: no write is sent"


pullsPath :: RepoRef -> [Text] -> ApiPath
pullsPath repo rest = apiPath $ repoSegments repo <> ["pulls"] <> rest


numberText :: ForgeNumber -> Text
numberText number = T.pack $ show number.unForgeNumber
