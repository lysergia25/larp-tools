{-# LANGUAGE TypeFamilies #-}

-- | Reading where a repository's tags and branches point, through the API.
module LarpTools.Forge.Effect.Refs
    ( Refs (..)
    , getTagCommit
    , getBranchCommit
    , runRefsHttp
    , runRefsForgejo
    , runRefsGitHub
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, clientForge, getOne)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Types (BranchName (..), RepoRef, Sha, Tag (..), apiPath, renderSha, repoSegments)
import LarpTools.Forge.Wire (decodeBranchCommit, decodeTagCommit)
import LarpTools.Log (Log)

import LarpTools.Forge.Wire.GitHub qualified as GitHub


-- | The ref reads.
data Refs :: Effect where
    GetTagCommit :: RepoRef -> Tag -> Refs m (Either ApiFailure Sha)
    GetBranchCommit :: RepoRef -> BranchName -> Refs m (Either ApiFailure Sha)


type instance DispatchOf Refs = Dynamic


-- | The commit a tag names (peeled); 'LarpTools.Forge.Error.NotFound'
-- when there is no such tag.
getTagCommit :: (Refs :> es) => RepoRef -> Tag -> Eff es (Either ApiFailure Sha)
getTagCommit repo tag = send $ GetTagCommit repo tag


-- | A branch's tip; 'LarpTools.Forge.Error.NotFound' when there is no such
-- branch.
getBranchCommit :: (Refs :> es) => RepoRef -> BranchName -> Eff es (Either ApiFailure Sha)
getBranchCommit repo branch = send $ GetBranchCommit repo branch


-- | Answer from the client's forge.
runRefsHttp :: (IOE :> es, Log :> es) => Client -> Eff (Refs : es) a -> Eff es a
runRefsHttp client = case clientForge client of
    Forgejo -> runRefsForgejo client
    GitHub -> runRefsGitHub client


-- | Answer from a Forgejo host.
runRefsForgejo :: (IOE :> es, Log :> es) => Client -> Eff (Refs : es) a -> Eff es a
runRefsForgejo client = interpret_ $ \case
    GetTagCommit repo tag ->
        getOne client (apiPath $ repoSegments repo <> ["tags", tag.unTag]) [] decodeTagCommit
    GetBranchCommit repo branch ->
        getOne client (apiPath $ repoSegments repo <> ["branches", branch.unBranchName]) [] decodeBranchCommit


-- | Answer from GitHub: a tag is its git ref (@git/ref/tags/T@), peeled
-- through annotated tag objects (@git/tags/S@) to the commit, at most
-- 'maxPeel' deep; a branch its @branches/B@.
runRefsGitHub :: (IOE :> es, Log :> es) => Client -> Eff (Refs : es) a -> Eff es a
runRefsGitHub client = interpret_ $ \case
    GetTagCommit repo tag ->
        getOne client (apiPath $ repoSegments repo <> ["git", "ref", "tags", tag.unTag]) [] GitHub.decodeTagRef >>= \case
            Left failure -> pure $ Left failure
            Right first -> peel repo maxPeel first
    GetBranchCommit repo branch ->
        getOne client (apiPath $ repoSegments repo <> ["branches", branch.unBranchName]) [] GitHub.decodeBranchCommit
  where
    peel repo depth = \case
        GitHub.TagCommit sha -> pure $ Right sha
        GitHub.TagObject sha
            | depth <= (0 :: Int) -> pure $ Left $ Undecodable (tagObject repo sha) "a tag names tags more than three deep"
            | otherwise ->
                getOne client (tagObject repo sha) [] GitHub.decodeTagObject >>= \case
                    Left failure -> pure $ Left failure
                    Right next -> peel repo (depth - 1) next
    tagObject repo sha = apiPath $ repoSegments repo <> ["git", "tags", renderSha sha]


-- | How many annotated tags a tag may name in a row.
maxPeel :: Int
maxPeel = 3
