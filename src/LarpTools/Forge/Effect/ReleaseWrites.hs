{-# LANGUAGE TypeFamilies #-}

{- | Writing releases: create one, attach a file, delete an attachment,
replace the title and body. A function without this effect cannot change
a release. None of these is retried ("LarpTools.Forge.Http").
-}
module LarpTools.Forge.Effect.ReleaseWrites
    ( ReleaseWrites (..)
    , createRelease
    , uploadAsset
    , deleteAsset
    , editRelease
    , runReleaseWritesHttp
    , runReleaseWritesRefused
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, deleteOne, patchOne, postOne, uploadOne)
import LarpTools.Forge.Release (Asset, AssetId (..), AssetName (..), NewRelease, Release, ReleaseEdit, ReleaseId (..))
import LarpTools.Forge.Types (ApiPath, RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeAsset, decodeRelease, encodeNewRelease, encodeReleaseEdit)
import LarpTools.Log (Log)


-- | The release writes.
data ReleaseWrites :: Effect where
    CreateRelease :: RepoRef -> NewRelease -> ReleaseWrites m (Either ApiFailure Release)
    UploadAsset :: RepoRef -> ReleaseId -> AssetName -> FilePath -> ReleaseWrites m (Either ApiFailure Asset)
    DeleteAsset :: RepoRef -> ReleaseId -> AssetId -> ReleaseWrites m (Either ApiFailure ())
    EditRelease :: RepoRef -> ReleaseId -> ReleaseEdit -> ReleaseWrites m (Either ApiFailure Release)


type instance DispatchOf ReleaseWrites = Dynamic


-- | Create a release; the forge makes its tag at the target branch's tip.
-- A failure may still have created it: the caller looks before trying
-- again.
createRelease :: (ReleaseWrites :> es) => RepoRef -> NewRelease -> Eff es (Either ApiFailure Release)
createRelease repo new = send $ CreateRelease repo new


-- | Attach a local file to a release under a name.
uploadAsset :: (ReleaseWrites :> es) => RepoRef -> ReleaseId -> AssetName -> FilePath -> Eff es (Either ApiFailure Asset)
uploadAsset repo release name file = send $ UploadAsset repo release name file


-- | Delete one of a release's files.
deleteAsset :: (ReleaseWrites :> es) => RepoRef -> ReleaseId -> AssetId -> Eff es (Either ApiFailure ())
deleteAsset repo release asset = send $ DeleteAsset repo release asset


-- | Replace a release's title and body.
editRelease :: (ReleaseWrites :> es) => RepoRef -> ReleaseId -> ReleaseEdit -> Eff es (Either ApiFailure Release)
editRelease repo release edit = send $ EditRelease repo release edit


-- | Write to the forge.
runReleaseWritesHttp :: (IOE :> es, Log :> es) => Client -> Eff (ReleaseWrites : es) a -> Eff es a
runReleaseWritesHttp client = interpret_ $ \case
    CreateRelease repo new ->
        postOne client (releasesPath repo []) (encodeNewRelease new) decodeRelease
    UploadAsset repo release name file ->
        uploadOne client (assetsPath repo release []) [("name", name.unAssetName)] name.unAssetName file decodeAsset
    DeleteAsset repo release asset ->
        deleteOne client (assetsPath repo release [T.pack $ show asset.unAssetId])
    EditRelease repo release edit ->
        patchOne client (releasesPath repo [T.pack $ show release.unReleaseId]) (encodeReleaseEdit edit) decodeRelease


-- | Send nothing: every write is refused, for a dry run.
runReleaseWritesRefused :: Eff (ReleaseWrites : es) a -> Eff es a
runReleaseWritesRefused = interpret_ $ \case
    CreateRelease repo _ -> pure $ Left $ refused $ releasesPath repo []
    UploadAsset repo release _ _ -> pure $ Left $ refused $ assetsPath repo release []
    DeleteAsset repo release asset -> pure $ Left $ refused $ assetsPath repo release [T.pack $ show asset.unAssetId]
    EditRelease repo release _ -> pure $ Left $ refused $ releasesPath repo [T.pack $ show release.unReleaseId]
  where
    refused path = Forbidden path "dry run: no write is sent"


releasesPath :: RepoRef -> [T.Text] -> ApiPath
releasesPath repo rest = apiPath $ repoSegments repo <> ["releases"] <> rest


assetsPath :: RepoRef -> ReleaseId -> [T.Text] -> ApiPath
assetsPath repo release rest = releasesPath repo $ [T.pack $ show release.unReleaseId, "assets"] <> rest
