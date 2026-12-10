{-# LANGUAGE TypeFamilies #-}

-- | Reading releases.
module LarpTools.Forge.Effect.Releases
    ( Releases (..)
    , getReleaseByTag
    , listReleases
    , getLatestRelease
    , runReleasesHttp
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, getOne, getPages)
import LarpTools.Forge.Release (Release)
import LarpTools.Forge.Types (RepoRef, Tag (..), apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeRelease)
import LarpTools.Log (Log)


-- | The release operations.
data Releases :: Effect where
    GetReleaseByTag :: RepoRef -> Tag -> Releases m (Either ApiFailure Release)
    ListReleases :: RepoRef -> Releases m (Either ApiFailure [Release])
    GetLatestRelease :: RepoRef -> Releases m (Either ApiFailure Release)


type instance DispatchOf Releases = Dynamic


-- | The release of a tag; 'LarpTools.Forge.Error.NotFound' when there is
-- none.
getReleaseByTag :: (Releases :> es) => RepoRef -> Tag -> Eff es (Either ApiFailure Release)
getReleaseByTag repo tag = send $ GetReleaseByTag repo tag


-- | Every release, drafts included when the token may see them; newest
-- first.
listReleases :: (Releases :> es) => RepoRef -> Eff es (Either ApiFailure [Release])
listReleases = send . ListReleases


-- | The release the forge marks Latest: the newest published one that is
-- not a pre-release; 'LarpTools.Forge.Error.NotFound' when there is none.
getLatestRelease :: (Releases :> es) => RepoRef -> Eff es (Either ApiFailure Release)
getLatestRelease = send . GetLatestRelease


-- | Answer from the forge.
runReleasesHttp :: (IOE :> es, Log :> es) => Client -> Eff (Releases : es) a -> Eff es a
runReleasesHttp client = interpret_ $ \case
    GetReleaseByTag repo tag ->
        getOne client (apiPath $ repoSegments repo <> ["releases", "tags", tag.unTag]) [] decodeRelease
    ListReleases repo ->
        getPages client (apiPath $ repoSegments repo <> ["releases"]) [] decodeRelease
    GetLatestRelease repo ->
        getOne client (apiPath $ repoSegments repo <> ["releases", "latest"]) [] decodeRelease
