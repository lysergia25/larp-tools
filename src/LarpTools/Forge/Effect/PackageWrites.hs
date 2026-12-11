{-# LANGUAGE TypeFamilies #-}

{- | Writing the package registry: upload a file as a version of an
owner's generic package, delete a version. A function without this effect
cannot change a package. Neither is retried ("LarpTools.Forge.Http").
-}
module LarpTools.Forge.Effect.PackageWrites
    ( PackageWrites (..)
    , putPackageFile
    , deletePackageVersion
    , runPackageWritesHttp
    , runPackageWritesForgejo
    , runPackageWritesRefused
    ) where

import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import LarpTools.Forge.Effect.Internal (unsupported)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, clientForge, deleteOne, putFile)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Package (PackageName (..), PackageVersion (..), packageFilePath)
import LarpTools.Forge.Types (ApiPath, Owner (..), apiPath)
import LarpTools.Log (Log)


-- | The registry writes.
data PackageWrites :: Effect where
    PutPackageFile :: Owner -> PackageName -> PackageVersion -> Text -> FilePath -> PackageWrites m (Either ApiFailure ())
    DeletePackageVersion :: Owner -> PackageName -> PackageVersion -> PackageWrites m (Either ApiFailure ())


type instance DispatchOf PackageWrites = Dynamic


-- | Upload a local file under a name as (a file of) a version; the forge
-- makes the version. A file of that name already there is
-- 'LarpTools.Forge.Error.Rejected' (409).
putPackageFile :: (PackageWrites :> es) => Owner -> PackageName -> PackageVersion -> Text -> FilePath -> Eff es (Either ApiFailure ())
putPackageFile owner name version file path = send $ PutPackageFile owner name version file path


-- | Delete a version and its files.
deletePackageVersion :: (PackageWrites :> es) => Owner -> PackageName -> PackageVersion -> Eff es (Either ApiFailure ())
deletePackageVersion owner name version = send $ DeletePackageVersion owner name version


-- | Write to the client's forge; GitHub has no generic packages, so
-- there every write is 'Unsupported' (nothing is sent).
runPackageWritesHttp :: (IOE :> es, Log :> es) => Client -> Eff (PackageWrites : es) a -> Eff es a
runPackageWritesHttp client = case clientForge client of
    Forgejo -> runPackageWritesForgejo client
    GitHub -> interpret_ $ \case
        PutPackageFile {} -> pure none
        DeletePackageVersion {} -> pure none
  where
    none :: Either ApiFailure a
    none = unsupported client "GitHub has no generic package registry; test builds are pre-releases there"


-- | Write to a Forgejo host.
runPackageWritesForgejo :: (IOE :> es, Log :> es) => Client -> Eff (PackageWrites : es) a -> Eff es a
runPackageWritesForgejo client = interpret_ $ \case
    PutPackageFile owner name version file path -> putFile client (packageFilePath owner name version file) path
    DeletePackageVersion owner name version -> deleteOne client (versionPath owner name version)


-- | Send nothing: every write is refused, for a dry run.
runPackageWritesRefused :: Eff (PackageWrites : es) a -> Eff es a
runPackageWritesRefused = interpret_ $ \case
    PutPackageFile owner name version file _ -> pure $ Left $ refused $ packageFilePath owner name version file
    DeletePackageVersion owner name version -> pure $ Left $ refused $ versionPath owner name version
  where
    refused path = Forbidden path "dry run: no write is sent"


-- | A version, under the API root.
versionPath :: Owner -> PackageName -> PackageVersion -> ApiPath
versionPath owner name version = apiPath ["packages", owner.unOwner, "generic", name.unPackageName, version.unPackageVersion]
