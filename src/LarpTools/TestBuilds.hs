{- | @larp-tools package list|rm@: the test builds ("LarpTools.TestStore":
versions of the fork owner's generic package @larp-test@ on Forgejo,
pre-releases of the fork on GitHub) listed with what limits them, or one
removed and read back as gone. A release removes those its play holds;
this is for the rest.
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

import LarpTools.Forge.Effect.PackageWrites (PackageWrites)
import LarpTools.Forge.Effect.Packages (Packages)
import LarpTools.Forge.Effect.RefWrites (RefWrites)
import LarpTools.Forge.Effect.Refs (Refs)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites)
import LarpTools.Forge.Effect.Releases (Releases)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Package (PackageName (..), PackageVersion (..))
import LarpTools.Forge.Release (Release (..))
import LarpTools.Forge.Types (Owner (..), RepoRef (..), Tag (..), renderRepoRef)
import LarpTools.Forge.WriteFailure (WriteFailure (..), classifyWrite, describeWriteFailure, writeExitCode)
import LarpTools.Publish.Tester (testPackage)
import LarpTools.Styled (Styled, plain, warnLine)
import LarpTools.TestStore
    ( Limits
    , Place (..)
    , StoredTest (..)
    , TestStore (..)
    , buildName
    , deleteTest
    , deletionPlan
    , describeDeletion
    , findTest
    , limitLines
    , listTests
    , readLimits
    )


-- | The test builds, newest first, and what limits them (a failure when
-- that could not be read).
data Listing = Listing
    { store :: TestStore
    , entries :: [StoredTest]
    , limits :: Either ApiFailure Limits
    }
    deriving stock (Eq, Show)


-- | The store's test builds and its limits.
listTestBuilds :: (Packages :> es, Releases :> es) => TestStore -> Eff es (Either ApiFailure Listing)
listTestBuilds store =
    listTests store >>= \case
        Left failure -> pure $ Left failure
        Right entries -> do
            limits <- readLimits store
            pure $ Right Listing {store, entries, limits}


-- | One line per build (@VERSION  CREATED@, or @VERSION  pre-release TAG@
-- on GitHub), then the limits; a quota that cannot be read is a warning.
renderListing :: Listing -> [Styled]
renderListing l =
    map
        plain
        ( case l.entries of
            [] -> ["test builds: none in " <> place]
            es -> ["test builds: " <> T.pack (show $ length es) <> " in " <> place] <> map entry es
        )
        <> either (\failure -> [warnLine "" $ "cannot read the quota: " <> describeApiFailure failure]) (map plain . limitLines) l.limits
  where
    place = case l.store.forge of
        Forgejo -> l.store.fork.owner.unOwner <> "'s registry (" <> testPackage.unPackageName <> ")"
        GitHub -> renderRepoRef l.store.fork <> "'s pre-releases"
    entry e =
        e.version.unPackageVersion <> "  " <> case (e.place, e.created) of
            (AsPreRelease r, _) -> "pre-release " <> r.tag.unTag
            (InRegistry, Just t) -> time t
            (InRegistry, Nothing) -> "?"
    time :: UTCTime -> Text
    time = T.pack . iso8601Show


-- | Why a removal stopped.
data RemoveError
    = -- | There is no such test build: nothing to delete.
      NoSuchVersion PackageVersion
    | -- | A read failed.
      ReadFailed ApiFailure
    | -- | A delete failed (whether it may have happened is in it).
      DeleteFailed WriteFailure
    | -- | Deleted, but still there.
      StillThere PackageVersion
    deriving stock (Eq, Show)


-- | Delete a test build: it must be there; after the delete it must be
-- gone. A dry run only checks it is there and says what would go.
removeTestBuild
    :: (Packages :> es, Releases :> es, Refs :> es, PackageWrites :> es, ReleaseWrites :> es, RefWrites :> es)
    => TestStore
    -> PackageVersion
    -> Bool
    -> Eff es (Either RemoveError Text)
removeTestBuild store version dry =
    findTest store version >>= \case
        Left failure -> pure $ Left $ ReadFailed failure
        Right Nothing -> pure $ Left $ NoSuchVersion version
        Right (Just stored)
            | dry ->
                deletionPlan store stored >>= \case
                    Left failure -> pure $ Left $ ReadFailed failure
                    Right plan ->
                        pure $
                            Right $
                                "dry run; without --dry-run it deletes "
                                    <> T.intercalate ", " (buildName store.forge version : describeDeletion plan)
                                    <> " and reads back that it is gone"
            | otherwise ->
                deleteTest store stored >>= \case
                    Left failure -> pure $ Left $ DeleteFailed $ classifyWrite failure
                    Right done ->
                        findTest store version >>= \case
                            Right Nothing -> pure $ Right $ T.intercalate "\n" done
                            Left failure -> pure $ Left $ ReadFailed failure
                            Right (Just _) -> pure $ Left $ StillThere version


-- | One message for a person.
describeRemoveError :: RemoveError -> Text
describeRemoveError = \case
    NoSuchVersion v -> "no test build " <> v.unPackageVersion <> " (larp-tools package list names them); nothing was deleted"
    ReadFailed failure -> describeApiFailure failure
    DeleteFailed failure -> describeWriteFailure failure
    StillThere v -> "deleted " <> v.unPackageVersion <> ", but the forge still has it: check by hand"


-- | 1 a read failed or the build is still there; 3 nothing to delete or
-- the delete refused; 5 the delete may have happened.
removeExitCode :: RemoveError -> Int
removeExitCode = \case
    NoSuchVersion _ -> 3
    ReadFailed _ -> 1
    DeleteFailed failure -> writeExitCode failure
    StillThere _ -> 1
