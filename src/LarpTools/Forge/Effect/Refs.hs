{-# LANGUAGE TypeFamilies #-}

-- | Reading where a repository's tags and branches point, through the API.
module LarpTools.Forge.Effect.Refs
    ( Refs (..)
    , getTagCommit
    , getBranchCommit
    , runRefsHttp
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, getOne)
import LarpTools.Forge.Types (BranchName (..), RepoRef, Sha, Tag (..), apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeBranchCommit, decodeTagCommit)
import LarpTools.Log (Log)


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


-- | Answer from the forge.
runRefsHttp :: (IOE :> es, Log :> es) => Client -> Eff (Refs : es) a -> Eff es a
runRefsHttp client = interpret_ $ \case
    GetTagCommit repo tag ->
        getOne client (apiPath $ repoSegments repo <> ["tags", tag.unTag]) [] decodeTagCommit
    GetBranchCommit repo branch ->
        getOne client (apiPath $ repoSegments repo <> ["branches", branch.unBranchName]) [] decodeBranchCommit
