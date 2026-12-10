{-# LANGUAGE TypeFamilies #-}

{- | Reading the package registry: an owner's versions of one generic
package, one version, and the account's quota.
-}
module LarpTools.Forge.Effect.Packages
    ( Packages (..)
    , listPackageVersions
    , getPackageVersion
    , getQuota
    , runPackagesHttp
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, getOne, getPages)
import LarpTools.Forge.Package (PackageEntry (..), PackageName (..), PackageVersion (..), Quota)
import LarpTools.Forge.Types (Owner (..), apiPath)
import LarpTools.Forge.Wire (decodePackage, decodeQuota)
import LarpTools.Log (Log)


-- | The registry reads.
data Packages :: Effect where
    ListPackageVersions :: Owner -> PackageName -> Packages m (Either ApiFailure [PackageEntry])
    GetPackageVersion :: Owner -> PackageName -> PackageVersion -> Packages m (Either ApiFailure PackageEntry)
    GetQuota :: Packages m (Either ApiFailure Quota)


type instance DispatchOf Packages = Dynamic


-- | Every version of the owner's generic package of that name, as the
-- forge lists them (newest first).
listPackageVersions :: (Packages :> es) => Owner -> PackageName -> Eff es (Either ApiFailure [PackageEntry])
listPackageVersions owner name = send $ ListPackageVersions owner name


-- | One version; 'LarpTools.Forge.Error.NotFound' when there is none.
getPackageVersion :: (Packages :> es) => Owner -> PackageName -> PackageVersion -> Eff es (Either ApiFailure PackageEntry)
getPackageVersion owner name version = send $ GetPackageVersion owner name version


-- | The token's account's quota; 'LarpTools.Forge.Error.NotFound' when
-- the host keeps none.
getQuota :: (Packages :> es) => Eff es (Either ApiFailure Quota)
getQuota = send GetQuota


-- | Answer from the forge. The listing's name filter (@q@) matches parts
-- of names, so only the exact name is kept.
runPackagesHttp :: (IOE :> es, Log :> es) => Client -> Eff (Packages : es) a -> Eff es a
runPackagesHttp client = interpret_ $ \case
    ListPackageVersions owner name ->
        fmap (filter ((== name) . (.name)))
            <$> getPages client (apiPath ["packages", owner.unOwner]) [("type", "generic"), ("q", name.unPackageName)] decodePackage
    GetPackageVersion owner name version ->
        getOne client (apiPath ["packages", owner.unOwner, "generic", name.unPackageName, version.unPackageVersion]) [] decodePackage
    GetQuota -> getOne client (apiPath ["user", "quota"]) [] decodeQuota
