{-# LANGUAGE TypeFamilies #-}

{- | Writing pull requests: open one from a branch of the fork, change a
title, and mark a draft ready. A function without this effect cannot
open or edit a pull request. None is retried ("LarpTools.Forge.Http").
-}
module LarpTools.Forge.Effect.PullWrites
    ( PullWrites (..)
    , createPull
    , editPullTitle
    , markReady
    , runPullWritesHttp
    , runPullWritesForgejo
    , runPullWritesGitHub
    , runPullWritesRefused
    ) where

import Control.Monad (when)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Aeson (object, (.=))
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import LarpTools.Forge.Effect.Internal (numberText, unsupported)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, clientForge, getOne, patchOne, postGraphQL, postOne)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Pull (NewPull, PullRequest)
import LarpTools.Forge.Types (ApiPath, ForgeNumber, RepoRef, apiPath, graphqlPath, repoSegments)
import LarpTools.Forge.Wire (decodePull, encodeNewPull, encodeTitleEdit)
import LarpTools.Log (Log)

import LarpTools.Forge.Wire.GitHub qualified as GitHub


-- | The pull request writes.
data PullWrites :: Effect where
    CreatePull :: RepoRef -> NewPull -> PullWrites m (Either ApiFailure PullRequest)
    EditPullTitle :: RepoRef -> ForgeNumber -> Text -> PullWrites m (Either ApiFailure PullRequest)
    MarkReady :: RepoRef -> ForgeNumber -> PullWrites m (Either ApiFailure PullRequest)


type instance DispatchOf PullWrites = Dynamic


-- | Open a pull request into the repository (the upstream), a draft if
-- the new pull request says so. The forge refuses (409 or 422) when an
-- open one from the same head into the same base exists.
createPull :: (PullWrites :> es) => RepoRef -> NewPull -> Eff es (Either ApiFailure PullRequest)
createPull repo new = send $ CreatePull repo new


-- | Replace a pull request's title, nothing else. The title must not be
-- empty: Forgejo ignores an empty one without an error.
editPullTitle :: (PullWrites :> es) => RepoRef -> ForgeNumber -> Text -> Eff es (Either ApiFailure PullRequest)
editPullTitle repo number title = send $ EditPullTitle repo number title


-- | Clear a draft's draft flag, and answer the pull request after. Only
-- GitHub has the flag; on Forgejo a draft is its title
-- ('editPullTitle'), and this is 'Unsupported'.
markReady :: (PullWrites :> es) => RepoRef -> ForgeNumber -> Eff es (Either ApiFailure PullRequest)
markReady repo number = send $ MarkReady repo number


-- | Write to the client's forge.
runPullWritesHttp :: (IOE :> es, Log :> es) => Client -> Eff (PullWrites : es) a -> Eff es a
runPullWritesHttp client = case clientForge client of
    Forgejo -> runPullWritesForgejo client
    GitHub -> runPullWritesGitHub client


-- | Write to a Forgejo host.
runPullWritesForgejo :: (IOE :> es, Log :> es) => Client -> Eff (PullWrites : es) a -> Eff es a
runPullWritesForgejo client = interpret_ $ \case
    CreatePull repo new -> postOne client (pullsPath repo []) (encodeNewPull new) decodePull
    EditPullTitle repo number title -> patchOne client (pullsPath repo [numberText number]) (encodeTitleEdit title) decodePull
    MarkReady _ _ -> pure $ unsupported client "Forgejo has no draft flag: a draft is its title (pr ready edits it)"


-- | Write to GitHub. Marking ready is GraphQL's
-- @markPullRequestReadyForReview@ (REST cannot clear the flag), on the
-- pull request's @node_id@; the answer must say it is no longer a draft.
runPullWritesGitHub :: (IOE :> es, Log :> es) => Client -> Eff (PullWrites : es) a -> Eff es a
runPullWritesGitHub client = interpret_ $ \case
    CreatePull repo new -> postOne client (pullsPath repo []) (GitHub.encodeNewPull new) GitHub.decodePull
    EditPullTitle repo number title ->
        patchOne client (pullsPath repo [numberText number]) (encodeTitleEdit title) GitHub.decodePull
    MarkReady repo number -> runExceptT $ do
        let path = pullsPath repo [numberText number]
        node <- ExceptT $ getOne client path [] GitHub.decodeNodeId
        stillDraft <- ExceptT $ postGraphQL client GitHub.readyMutation (object ["id" .= node]) GitHub.decodeReadyAnswer
        when stillDraft $ throwE $ GraphQLErrors graphqlPath ["the pull request is still a draft after markPullRequestReadyForReview"]
        ExceptT $ getOne client path [] GitHub.decodePull


-- | Send nothing: every write fails as forbidden. A dry run runs with
-- this, so it cannot write even if the command tried to.
runPullWritesRefused :: Eff (PullWrites : es) a -> Eff es a
runPullWritesRefused = interpret_ $ \case
    CreatePull repo _ -> pure $ Left $ refused $ pullsPath repo []
    EditPullTitle repo number _ -> pure $ Left $ refused $ pullsPath repo [numberText number]
    MarkReady _ _ -> pure $ Left $ refused graphqlPath
  where
    refused path = Forbidden path "dry run: no write is sent"


pullsPath :: RepoRef -> [Text] -> ApiPath
pullsPath repo rest = apiPath $ repoSegments repo <> ["pulls"] <> rest
