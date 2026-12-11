{-# LANGUAGE TypeFamilies #-}

{- | Writing releases: create one, attach a file, delete an attachment,
replace the title and body, delete a release. A function without this
effect cannot change a release. None of these is retried
("LarpTools.Forge.Http").
-}
module LarpTools.Forge.Effect.ReleaseWrites
    ( ReleaseWrites (..)
    , createRelease
    , uploadAsset
    , deleteAsset
    , editRelease
    , deleteRelease
    , runReleaseWritesHttp
    , runReleaseWritesForgejo
    , runReleaseWritesGitHub
    , runReleaseWritesRefused
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, clientForge, deleteOne, patchOne, postOne, uploadOne, uploadRaw)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Release (Asset, AssetId (..), AssetName (..), NewRelease, Release, ReleaseEdit, ReleaseId (..))
import LarpTools.Forge.Types (ApiPath, RepoRef, apiPath, repoSegments, uploadsPath)
import LarpTools.Forge.Wire (decodeAsset, decodeRelease, encodeNewRelease, encodeReleaseEdit)
import LarpTools.Log (Log)

import LarpTools.Forge.Wire.GitHub qualified as GitHub


-- | The release writes.
data ReleaseWrites :: Effect where
    CreateRelease :: RepoRef -> NewRelease -> ReleaseWrites m (Either ApiFailure Release)
    UploadAsset :: RepoRef -> ReleaseId -> AssetName -> FilePath -> ReleaseWrites m (Either ApiFailure Asset)
    DeleteAsset :: RepoRef -> ReleaseId -> AssetId -> ReleaseWrites m (Either ApiFailure ())
    EditRelease :: RepoRef -> ReleaseId -> ReleaseEdit -> ReleaseWrites m (Either ApiFailure Release)
    DeleteRelease :: RepoRef -> ReleaseId -> ReleaseWrites m (Either ApiFailure ())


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


-- | Delete a release and its files. Its tag stays ("LarpTools.Forge.Effect.RefWrites" deletes one).
deleteRelease :: (ReleaseWrites :> es) => RepoRef -> ReleaseId -> Eff es (Either ApiFailure ())
deleteRelease repo release = send $ DeleteRelease repo release


-- | Write to the client's forge.
runReleaseWritesHttp :: (IOE :> es, Log :> es) => Client -> Eff (ReleaseWrites : es) a -> Eff es a
runReleaseWritesHttp client = case clientForge client of
    Forgejo -> runReleaseWritesForgejo client
    GitHub -> runReleaseWritesGitHub client


-- | Write to a Forgejo host: a file is uploaded as the multipart field
-- @attachment@.
runReleaseWritesForgejo :: (IOE :> es, Log :> es) => Client -> Eff (ReleaseWrites : es) a -> Eff es a
runReleaseWritesForgejo client = interpret_ $ \case
    CreateRelease repo new ->
        postOne client (releasesPath repo []) (encodeNewRelease new) decodeRelease
    UploadAsset repo release name file ->
        uploadOne client (assetsPath repo release []) [("name", name.unAssetName)] name.unAssetName file decodeAsset
    DeleteAsset repo release asset ->
        deleteOne client (assetsPath repo release [idText asset.unAssetId])
    EditRelease repo release edit ->
        patchOne client (releasesPath repo [idText release.unReleaseId]) (encodeReleaseEdit edit) decodeRelease
    DeleteRelease repo release ->
        deleteOne client (releasesPath repo [idText release.unReleaseId])


-- | Write to GitHub: a file is uploaded raw to the upload host
-- (@uploads.github.com/repos/{o}/{r}/releases/{id}/assets?name=@); an
-- asset is deleted by its id alone (@releases/assets/{id}@).
runReleaseWritesGitHub :: (IOE :> es, Log :> es) => Client -> Eff (ReleaseWrites : es) a -> Eff es a
runReleaseWritesGitHub client = interpret_ $ \case
    CreateRelease repo new ->
        postOne client (releasesPath repo []) (GitHub.encodeNewRelease new) GitHub.decodeRelease
    UploadAsset repo release name file ->
        uploadRaw
            client
            (uploadsPath $ repoSegments repo <> ["releases", idText release.unReleaseId, "assets"])
            [("name", name.unAssetName)]
            file
            decodeAsset
    DeleteAsset repo _ asset ->
        deleteOne client (releasesPath repo ["assets", idText asset.unAssetId])
    EditRelease repo release edit ->
        patchOne client (releasesPath repo [idText release.unReleaseId]) (encodeReleaseEdit edit) GitHub.decodeRelease
    DeleteRelease repo release ->
        deleteOne client (releasesPath repo [idText release.unReleaseId])


-- | Send nothing: every write is refused, for a dry run.
runReleaseWritesRefused :: Eff (ReleaseWrites : es) a -> Eff es a
runReleaseWritesRefused = interpret_ $ \case
    CreateRelease repo _ -> pure $ Left $ refused $ releasesPath repo []
    UploadAsset repo release _ _ -> pure $ Left $ refused $ assetsPath repo release []
    DeleteAsset repo release asset -> pure $ Left $ refused $ assetsPath repo release [idText asset.unAssetId]
    EditRelease repo release _ -> pure $ Left $ refused $ releasesPath repo [idText release.unReleaseId]
    DeleteRelease repo release -> pure $ Left $ refused $ releasesPath repo [idText release.unReleaseId]
  where
    refused path = Forbidden path "dry run: no write is sent"


releasesPath :: RepoRef -> [T.Text] -> ApiPath
releasesPath repo rest = apiPath $ repoSegments repo <> ["releases"] <> rest


assetsPath :: RepoRef -> ReleaseId -> [T.Text] -> ApiPath
assetsPath repo release rest = releasesPath repo $ [idText release.unReleaseId, "assets"] <> rest


idText :: (Show a) => a -> T.Text
idText = T.pack . show
