{-# LANGUAGE TypeFamilies #-}

{- | Deleting refs: a tag, a branch. A test build on GitHub is a release
on a branch and a tag; removing it removes those too. A function
without this effect cannot delete a ref. Never retried.
-}
module LarpTools.Forge.Effect.RefWrites
    ( RefWrites (..)
    , deleteTag
    , deleteBranch
    , runRefWritesHttp
    , runRefWritesForgejo
    , runRefWritesGitHub
    , runRefWritesRefused
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, clientForge, deleteOne)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Types (ApiPath, BranchName (..), RepoRef, Tag (..), apiPath, repoSegments)
import LarpTools.Log (Log)


-- | The ref deletions.
data RefWrites :: Effect where
    DeleteTag :: RepoRef -> Tag -> RefWrites m (Either ApiFailure ())
    DeleteBranch :: RepoRef -> BranchName -> RefWrites m (Either ApiFailure ())


type instance DispatchOf RefWrites = Dynamic


-- | Delete a tag (its release, if any, stays).
deleteTag :: (RefWrites :> es) => RepoRef -> Tag -> Eff es (Either ApiFailure ())
deleteTag repo tag = send $ DeleteTag repo tag


-- | Delete a branch. The forge refuses the default branch (422).
deleteBranch :: (RefWrites :> es) => RepoRef -> BranchName -> Eff es (Either ApiFailure ())
deleteBranch repo branch = send $ DeleteBranch repo branch


-- | Delete on the client's forge.
runRefWritesHttp :: (IOE :> es, Log :> es) => Client -> Eff (RefWrites : es) a -> Eff es a
runRefWritesHttp client = case clientForge client of
    Forgejo -> runRefWritesForgejo client
    GitHub -> runRefWritesGitHub client


-- | Delete on a Forgejo host (@tags/T@, @branches/B@).
runRefWritesForgejo :: (IOE :> es, Log :> es) => Client -> Eff (RefWrites : es) a -> Eff es a
runRefWritesForgejo client = interpret_ $ \case
    DeleteTag repo tag -> deleteOne client $ apiPath $ repoSegments repo <> ["tags", tag.unTag]
    DeleteBranch repo branch -> deleteOne client $ apiPath $ repoSegments repo <> ["branches", branch.unBranchName]


-- | Delete on GitHub: the git refs (@git/refs/tags/T@,
-- @git/refs/heads/B@), a branch's slashes kept as path segments.
runRefWritesGitHub :: (IOE :> es, Log :> es) => Client -> Eff (RefWrites : es) a -> Eff es a
runRefWritesGitHub client = interpret_ $ \case
    DeleteTag repo tag -> deleteOne client $ gitRef repo $ "tags" : T.splitOn "/" tag.unTag
    DeleteBranch repo branch -> deleteOne client $ gitRef repo $ "heads" : T.splitOn "/" branch.unBranchName
  where
    gitRef repo rest = apiPath $ repoSegments repo <> ["git", "refs"] <> rest


-- | Send nothing: every deletion is refused, for a dry run.
runRefWritesRefused :: Eff (RefWrites : es) a -> Eff es a
runRefWritesRefused = interpret_ $ \case
    DeleteTag repo tag -> pure $ Left $ refused $ apiPath $ repoSegments repo <> ["tags", tag.unTag]
    DeleteBranch repo branch -> pure $ Left $ refused $ apiPath $ repoSegments repo <> ["branches", branch.unBranchName]
  where
    refused :: ApiPath -> ApiFailure
    refused path = Forbidden path "dry run: no write is sent"
