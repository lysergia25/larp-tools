{- | @package list|rm@ on the fake registry: the listing with its quota
(kept, none kept, unreadable), and a removal: refused when the version is
not there, dry without a delete, read back as gone, and each failure with
its exit code. Decoys: another owner's and another package's versions.
-}
module LarpTools.TestBuildsTest
    ( tests
    ) where

import Data.Time (UTCTime (..), fromGregorian)
import Effectful (runPureEff)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Assert (assertContains, assertNotContains)
import LarpTools.Fake (FakeCall (..), StoredVersion (..), World (..), emptyWorld, runFake, runPackageWritesFake, runPackagesFake)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Package (PackageEntry (..), PackageName (..), PackageVersion (..), Quota (..), QuotaLimit (..))
import LarpTools.Forge.Types (Owner (..), apiPath)
import LarpTools.Forge.WriteFailure (WriteFailure (..))
import LarpTools.Publish.Tester (testPackage)
import LarpTools.TestBuilds (Listing (..), RemoveError (..), describeRemoveError, listTestBuilds, removeExitCode, removeTestBuild, renderListing)


tests :: TestTree
tests =
    testGroup
        "TestBuilds (fake registry)"
        [ testCase "list: the owner's larp-test versions, newest first, and the quota" $ do
            let quota = Quota {packagesUsed = 1048576, limits = [QuotaLimit 5242880 ["size:all"]]}
                (result, _, calls) = run world {quota = Right quota} $ listTestBuilds owner
            listing <- either (assertFailure . show) pure result
            map (.version) listing.entries @?= [PackageVersion "b-0000000000bb", PackageVersion "a-0000000000aa"]
            let shown = T.unlines $ renderListing listing
            assertContains "larp-test: 2 version(s) in user01's registry\nb-0000000000bb  2026-12-10T00:00:00Z\na-0000000000aa  2026-12-09T00:00:00Z\n" shown
            assertContains "quota: packages use 1048576 bytes (1 MiB)\nquota: limit 5242880 bytes (5 MiB) (size:all)\n" shown
            assertNotContains "decoy" shown
            calls @?= [ListedPackageVersions owner testPackage, AskedQuota]
        , testCase "list: no versions; a host without quotas says so; an unreadable quota warns" $ do
            let (none, _, _) = run emptyWorld $ listTestBuilds owner
            either (assertFailure . show) (assertContains "larp-test: no versions in user01's registry" . T.unlines . renderListing) none
            either (assertFailure . show) (assertContains "keeps no quota" . T.unlines . renderListing) none
            let (broken, _, _) = run world {quota = Left $ Unauthorized $ apiPath ["user", "quota"]} $ listTestBuilds owner
            either (assertFailure . show) (assertContains "WARN: cannot read the quota: /user/quota: 401" . T.unlines . renderListing) broken
            let (failed, _, _) = run world {blockedBy = Just $ ServerError (apiPath ["packages", "user01"]) 500} $ listTestBuilds owner
            either (const $ pure ()) (const $ assertFailure "expected the listing to fail") failed
        , testCase "rm: deleted and read back as gone; the other versions and the decoys stay" $ do
            let (result, after, calls) = run world $ removeTestBuild owner (PackageVersion "a-0000000000aa") False
            result @?= Right "deleted larp-test a-0000000000aa of user01"
            [v.version | v <- Map.findWithDefault [] (owner, testPackage) after.packages] @?= [PackageVersion "b-0000000000bb"]
            Map.size after.packages @?= 3
            calls
                @?= [ GotPackageVersion testPackage (PackageVersion "a-0000000000aa")
                    , DeletedPackageVersion testPackage (PackageVersion "a-0000000000aa")
                    , GotPackageVersion testPackage (PackageVersion "a-0000000000aa")
                    ]
        , testCase "rm --dry-run: checks the version is there and deletes nothing" $ do
            let (result, after, calls) = run world $ removeTestBuild owner (PackageVersion "a-0000000000aa") True
            either (assertFailure . show) (assertContains "dry run; without --dry-run it deletes larp-test a-0000000000aa of user01") result
            after.packages @?= world.packages
            [() | DeletedPackageVersion {} <- calls] @?= []
        , testCase "rm's failures: no such version (3), a refused delete (3), one that may have happened (5), a failed read (1)" $ do
            let removing w = (\(r, _, _) -> r) $ run w $ removeTestBuild owner (PackageVersion "a-0000000000aa") False
                failingDelete failure = world {failOn = \case DeletedPackageVersion {} -> Just failure; _ -> Nothing}
                path = apiPath ["packages", "user01", "generic", "larp-test", "a-0000000000aa"]
            -- Only another owner's and another package's: not there.
            case (\(r, _, _) -> r) $ run world $ removeTestBuild owner (PackageVersion "decoy-0000000000dd") False of
                Left e@(NoSuchVersion _) -> do
                    removeExitCode e @?= 3
                    assertContains "nothing was deleted" (describeRemoveError e)
                other -> assertFailure $ "expected no such version, got " <> show other
            case removing (failingDelete $ Forbidden path "no") of
                Left e@(DeleteFailed (NotPermitted _)) -> removeExitCode e @?= 3
                other -> assertFailure $ "expected a refused delete, got " <> show other
            case removing (failingDelete $ ServerError path 502) of
                Left e@(DeleteFailed (MaybeWritten _)) -> removeExitCode e @?= 5
                other -> assertFailure $ "expected a delete that may have happened, got " <> show other
            case removing world {failOn = \case GotPackageVersion {} -> Just (Unauthorized path); _ -> Nothing} of
                Left e@(ReadFailed _) -> removeExitCode e @?= 1
                other -> assertFailure $ "expected a failed read, got " <> show other
        ]
  where
    owner = Owner "user01"
    run w program = runPureEff $ runFake w $ runPackagesFake $ runPackageWritesFake program
    at day = UTCTime (fromGregorian 2026 12 day) 0
    version' name day = StoredVersion {version = PackageVersion name, created = at day, stored = []}
    world =
        emptyWorld
            { packages =
                Map.fromList
                    [ ((owner, testPackage), [version' "b-0000000000bb" 10, version' "a-0000000000aa" 9])
                    , ((Owner "someone", testPackage), [version' "decoy-0000000000dd" 9])
                    , ((owner, PackageName "other"), [version' "decoy-0000000000dd" 9])
                    ]
            }
