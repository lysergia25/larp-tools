{- | @larp-tools package list|rm@: the test builds (versions of the fork
owner's generic package @larp-test@, "LarpTools.Publish.Tester") listed
with the quota, or one removed and read back as gone. A release removes
those its play holds; this is for the rest.
-}
module LarpTools.TestBuilds
    ( -- * Listing
      Listing (..)
    , listTestBuilds
    , renderListing

      -- * Removing
    , RemoveError (..)
    , removeTestBuild
    , describeRemoveError
    , removeExitCode
    ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Effectful (Eff, (:>))

import Data.Text qualified as T

import LarpTools.Forge.Effect.PackageWrites (PackageWrites, deletePackageVersion)
import LarpTools.Forge.Effect.Packages (Packages, getPackageVersion, getQuota, listPackageVersions)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Package (PackageEntry (..), PackageName (..), PackageVersion (..), Quota, quotaLines)
import LarpTools.Forge.Types (Owner (..))
import LarpTools.Forge.WriteFailure (WriteFailure (..), classifyWrite, describeWriteFailure, writeExitCode)
import LarpTools.Publish.Tester (testPackage)


-- | The test builds, newest first, and the quota: 'Nothing' when the
-- host keeps none, a failure when it could not be read.
data Listing = Listing
    { owner :: Owner
    , entries :: [PackageEntry]
    , quotaRead :: Either ApiFailure (Maybe Quota)
    }
    deriving stock (Eq, Show)


-- | The owner's test builds and the quota.
listTestBuilds :: (Packages :> es) => Owner -> Eff es (Either ApiFailure Listing)
listTestBuilds owner =
    listPackageVersions owner testPackage >>= \case
        Left failure -> pure $ Left failure
        Right entries -> do
            quota <-
                getQuota >>= \case
                    Right q -> pure $ Right $ Just q
                    Left (NotFound _) -> pure $ Right Nothing
                    Left failure -> pure $ Left failure
            pure $ Right Listing {owner, entries, quotaRead = quota}


-- | One line per version (@VERSION  CREATED@), then the quota.
renderListing :: Listing -> [Text]
renderListing l =
    ( case l.entries of
        [] -> [package <> ": no versions in " <> l.owner.unOwner <> "'s registry"]
        es -> [package <> ": " <> T.pack (show $ length es) <> " version(s) in " <> l.owner.unOwner <> "'s registry"] <> [e.version.unPackageVersion <> "  " <> time e.created | e <- es]
    )
        <> either (\failure -> ["WARN: cannot read the quota: " <> describeApiFailure failure]) quotaLines l.quotaRead
  where
    package = testPackage.unPackageName
    time :: UTCTime -> Text
    time = T.pack . iso8601Show


-- | Why a removal stopped.
data RemoveError
    = -- | The owner has no such version: nothing to delete.
      NoSuchVersion PackageVersion
    | -- | A read failed.
      ReadFailed ApiFailure
    | -- | The delete failed (whether it may have happened is in it).
      DeleteFailed WriteFailure
    | -- | Deleted, but still listed.
      StillThere PackageVersion
    deriving stock (Eq, Show)


-- | Delete a version: it must be there; after the delete it must be
-- gone. A dry run only checks it is there.
removeTestBuild :: (Packages :> es, PackageWrites :> es) => Owner -> PackageVersion -> Bool -> Eff es (Either RemoveError Text)
removeTestBuild owner version dry =
    getPackageVersion owner testPackage version >>= \case
        Left (NotFound _) -> pure $ Left $ NoSuchVersion version
        Left failure -> pure $ Left $ ReadFailed failure
        Right _
            | dry -> pure $ Right $ "dry run; without --dry-run it deletes " <> named <> " and reads back that it is gone"
            | otherwise ->
                deletePackageVersion owner testPackage version >>= \case
                    Left failure -> pure $ Left $ DeleteFailed $ classifyWrite failure
                    Right () ->
                        getPackageVersion owner testPackage version >>= \case
                            Left (NotFound _) -> pure $ Right $ "deleted " <> named
                            Left failure -> pure $ Left $ ReadFailed failure
                            Right _ -> pure $ Left $ StillThere version
  where
    named = testPackage.unPackageName <> " " <> version.unPackageVersion <> " of " <> owner.unOwner


-- | One message for a person.
describeRemoveError :: RemoveError -> Text
describeRemoveError = \case
    NoSuchVersion v -> "no version " <> v.unPackageVersion <> " of " <> testPackage.unPackageName <> " (larp-tools package list names them); nothing was deleted"
    ReadFailed failure -> describeApiFailure failure
    DeleteFailed failure -> describeWriteFailure failure
    StillThere v -> "deleted " <> v.unPackageVersion <> ", but the forge still has it: check by hand"


-- | 1 a read failed or the version is still there; 3 nothing to delete
-- or the delete refused; 5 the delete may have happened.
removeExitCode :: RemoveError -> Int
removeExitCode = \case
    NoSuchVersion _ -> 3
    ReadFailed _ -> 1
    DeleteFailed failure -> writeExitCode failure
    StillThere _ -> 1
