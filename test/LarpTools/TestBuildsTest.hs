{- | @package list|rm@ on the fakes, on both stores. Forgejo's registry:
the listing with its quota (kept, none kept, unreadable), and a removal
refused when the version is not there, dry without a delete, read back
as gone, each failure with its exit code; decoys are another owner's and
another package's versions. GitHub's pre-releases: the listing (decoys:
a stable release with a test tag, a pre-release with another tag), and a
removal that takes the release, its tag and its test/ branch, but keeps
a branch that moved on or is not a test/ branch.
-}
module LarpTools.TestBuildsTest
    ( tests
    ) where

import Data.Time (UTCTime (..), fromGregorian)
import Effectful (Eff, runPureEff)
import Effectful.State.Static.Local (State)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Assert (assertContains, assertNotContains, assertPlainAscii)
import LarpTools.Colour (PaletteColour (..))
import LarpTools.ColourAssert (assertColoured, assertUncoloured)
import LarpTools.Fake
    ( FakeCall (..)
    , StoredVersion (..)
    , World (..)
    , emptyWorld
    , fakeBase
    , onGitHub
    , runFake
    , runPackageWritesFake
    , runPackagesFake
    , runRefWritesFake
    , runRefsFake
    , runReleaseWritesFake
    , runReleasesFake
    )
import LarpTools.Forge.Effect.PackageWrites (PackageWrites)
import LarpTools.Forge.Effect.Packages (Packages)
import LarpTools.Forge.Effect.RefWrites (RefWrites)
import LarpTools.Forge.Effect.Refs (Refs)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites)
import LarpTools.Forge.Effect.Releases (Releases)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Package (PackageName (..), PackageVersion (..), Quota (..), QuotaLimit (..))
import LarpTools.Forge.Release (Channel (..), Publication (..), Release (..), ReleaseId (..))
import LarpTools.Forge.Types (BranchName (..), Login (..), Owner (..), RepoName (..), RepoRef (..), Sha, Tag (..), apiPath, mkSha)
import LarpTools.Forge.WriteFailure (WriteFailure (..))
import LarpTools.Publish.Tester (testPackage)
import LarpTools.Styled (plainText, styledLines)
import LarpTools.TestBuilds (Listing (..), RemoveError (..), describeRemoveError, listTestBuilds, removeExitCode, removeTestBuild, renderListing)
import LarpTools.TestStore (Deletion (..), Place (..), StoredTest (..), TestStore (..), parseTestTag, planDeletion, testTag)


tests :: TestTree
tests =
    testGroup
        "TestBuilds (fakes)"
        [ registry
        , preReleases
        , plans
        ]


registry :: TestTree
registry =
    testGroup
        "Forgejo's registry"
        [ testCase "list: the owner's larp-test versions, newest first, and the quota" $ do
            let quota = Quota {packagesUsed = 1048576, limits = [QuotaLimit 5242880 ["size:all"]]}
                (result, _, calls) = run world {quota = Right quota} $ listTestBuilds store
            listing <- either (assertFailure . show) pure result
            map (.version) listing.entries @?= [PackageVersion "b-0000000000bb", PackageVersion "a-0000000000aa"]
            let shown = plainText $ styledLines $ renderListing listing
            assertPlainAscii shown
            assertContains "test builds: 2 in user01's registry (larp-test)\nb-0000000000bb  2026-12-10T00:00:00Z\na-0000000000aa  2026-12-09T00:00:00Z\n" shown
            assertContains "quota: packages use 1048576 bytes (1 MiB)\nquota: limit 5242880 bytes (5 MiB) (size:all)\n" shown
            assertNotContains "decoy" shown
            calls @?= [ListedPackageVersions registryOwner testPackage, AskedQuota]
        , testCase "list: no versions; a host without quotas says so; an unreadable quota warns" $ do
            let (none, _, _) = run emptyWorld $ listTestBuilds store
            either (assertFailure . show) (assertContains "test builds: none in user01's registry" . plainText . styledLines . renderListing) none
            either (assertFailure . show) (assertContains "keeps no quota" . plainText . styledLines . renderListing) none
            let (broken, _, _) = run world {quota = Left $ Unauthorized $ apiPath ["user", "quota"]} $ listTestBuilds store
            either (assertFailure . show) (assertContains "WARN: cannot read the quota: /user/quota: 401" . plainText . styledLines . renderListing) broken
            either (assertFailure . show) (assertColoured Yellow "WARN" . styledLines . renderListing) broken
            either (assertFailure . show) (assertUncoloured "keeps no quota" . styledLines . renderListing) none
            let (failed, _, _) = run world {blockedBy = Just $ ServerError (apiPath ["packages", "user01"]) 500} $ listTestBuilds store
            either (const $ pure ()) (const $ assertFailure "expected the listing to fail") failed
        , testCase "rm: deleted and read back as gone; the other versions and the decoys stay" $ do
            let (result, after, calls) = run world $ removeTestBuild store (PackageVersion "a-0000000000aa") False
            result @?= Right "deleted larp-test a-0000000000aa"
            mapM_ assertPlainAscii result
            [v.version | v <- Map.findWithDefault [] (registryOwner, testPackage) after.packages] @?= [PackageVersion "b-0000000000bb"]
            Map.size after.packages @?= 3
            calls
                @?= [ GotPackageVersion testPackage (PackageVersion "a-0000000000aa")
                    , DeletedPackageVersion testPackage (PackageVersion "a-0000000000aa")
                    , GotPackageVersion testPackage (PackageVersion "a-0000000000aa")
                    ]
        , testCase "rm --dry-run: checks the version is there and deletes nothing" $ do
            let (result, after, calls) = run world $ removeTestBuild store (PackageVersion "a-0000000000aa") True
            either (assertFailure . show) (assertContains "dry run; without --dry-run it deletes larp-test a-0000000000aa") result
            after.packages @?= world.packages
            [() | DeletedPackageVersion {} <- calls] @?= []
        , testCase "rm's failures: no such version (3), a refused delete (3), one that may have happened (5), a failed read (1)" $ do
            let removing w = (\(r, _, _) -> r) $ run w $ removeTestBuild store (PackageVersion "a-0000000000aa") False
                failingDelete failure = world {failOn = \case DeletedPackageVersion {} -> Just failure; _ -> Nothing}
                path = apiPath ["packages", "user01", "generic", "larp-test", "a-0000000000aa"]
            -- Only another registryOwner's and another package's: not there.
            case (\(r, _, _) -> r) $ run world $ removeTestBuild store (PackageVersion "decoy-0000000000dd") False of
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
    store = TestStore {forge = Forgejo, baseUrl = fakeBase, fork = RepoRef registryOwner (RepoName "larp")}
    at day = UTCTime (fromGregorian 2026 12 day) 0
    version' name day = StoredVersion {version = PackageVersion name, created = at day, stored = []}
    world =
        emptyWorld
            { packages =
                Map.fromList
                    [ ((registryOwner, testPackage), [version' "b-0000000000bb" 10, version' "a-0000000000aa" 9])
                    , ((Owner "someone", testPackage), [version' "decoy-0000000000dd" 9])
                    , ((registryOwner, PackageName "other"), [version' "decoy-0000000000dd" 9])
                    ]
            }


preReleases :: TestTree
preReleases =
    testGroup
        "GitHub's pre-releases"
        [ testCase "list: the ghFork's pre-releases with a test tag, and GitHub's asset rules; no quota asked" $ do
            let (result, _, calls) = run ghWorld $ listTestBuilds store
            listing <- either (assertFailure . show) pure result
            map (.version) listing.entries @?= [PackageVersion "view-age-a7fa48393950", PackageVersion "loader-0000000000bb"]
            let shown = plainText $ styledLines $ renderListing listing
            assertPlainAscii shown
            assertContains "test builds: 2 in me/larp's pre-releases\nview-age-a7fa48393950  pre-release test-view-age-a7fa48393950\n" shown
            assertContains "up to 1000 per release, each under 2 GiB" shown
            assertNotContains "decoy" shown
            [() | AskedQuota <- calls] @?= []
        , testCase "rm: the pre-release, its tag and its test/ branch at the build's commit go; the rest stays" $ do
            let (result, after, calls) = run ghWorld $ removeTestBuild store viewAge False
            result @?= Right "deleted the pre-release test-view-age-a7fa48393950\ndeleted the tag test-view-age-a7fa48393950\ndeleted the branch test/view-age"
            map (.tag) (Map.findWithDefault [] ghFork after.releases) @?= [Tag "test-loader-0000000000bb", Tag "test-decoy-0000000000dd", Tag "v1.0.0"]
            Map.member (ghFork, Tag "test-view-age-a7fa48393950") after.tags @?= False
            Map.member (ghFork, BranchName "test/view-age") after.branches @?= False
            Map.member (ghFork, BranchName "test/loader") after.branches @?= True
            [r | DeletedRelease r <- calls] @?= [ReleaseId 11]
        , testCase "rm keeps a test/ branch that moved on, and a branch that is not a test/ one" $ do
            let moved = ghWorld {branches = Map.insert (ghFork, BranchName "test/view-age") commitB ghWorld.branches}
                (r1, after1, _) = run moved $ removeTestBuild store viewAge False
            either (assertFailure . show) (assertContains "the branch test/view-age stays: it moved past the build's commit") r1
            Map.member (ghFork, BranchName "test/view-age") after1.branches @?= True
            let onPlay = ghWorld {releases = Map.fromList [(ghFork, [release 11 "test-view-age-a7fa48393950" "test/view-age" PreRelease, release 12 "test-loader-0000000000bb" "me/play" PreRelease])], branches = Map.insert (ghFork, BranchName "me/play") commitB ghWorld.branches}
                (r2, after2, _) = run onPlay $ removeTestBuild store loader False
            either (assertFailure . show) (assertContains "the branch me/play stays: not a test/ branch") r2
            Map.member (ghFork, BranchName "me/play") after2.branches @?= True
        , testCase "rm --dry-run says what would go and deletes nothing; a stable release of a test tag is no test build" $ do
            let (result, after, calls) = run ghWorld $ removeTestBuild store viewAge True
            either (assertFailure . show) (assertContains "deletes the pre-release test-view-age-a7fa48393950, the tag test-view-age-a7fa48393950, the branch test/view-age") result
            after.releases @?= ghWorld.releases
            [() | DeletedRelease _ <- calls] @?= []
            let (decoy, _, _) = run ghWorld $ listTestBuilds store
            either (assertFailure . show) (\l -> map (.version) l.entries @?= [PackageVersion "view-age-a7fa48393950", PackageVersion "loader-0000000000bb"]) decoy
        , testCase "rm on a missing pre-release: nothing to delete (3)" $ do
            let (result, _, _) = run ghWorld $ removeTestBuild store (PackageVersion "nope-0000000000ff") False
            case result of
                Left e@(NoSuchVersion _) -> removeExitCode e @?= 3
                other -> assertFailure $ "expected no such version, got " <> show other
        ]
  where
    store = TestStore {forge = GitHub, baseUrl = fakeBase, fork = ghFork}
    viewAge = PackageVersion "view-age-a7fa48393950"
    loader = PackageVersion "loader-0000000000bb"


-- | What a deletion plans, purely.
plans :: TestTree
plans =
    testCase "planDeletion and the test tag: a branch only when test/ and at the tag's commit" $ do
        testTag (PackageVersion "a-0000000000aa") @?= Tag "test-a-0000000000aa"
        parseTestTag (Tag "test-a-0000000000aa") @?= Just (PackageVersion "a-0000000000aa")
        parseTestTag (Tag "test-v1.0.0") @?= Nothing
        parseTestTag (Tag "a-0000000000aa") @?= Nothing
        let stored rel = StoredTest {version = PackageVersion "a-0000000000aa", created = Nothing, place = AsPreRelease rel}
            r = release 1 "test-a-0000000000aa" "test/a" PreRelease
        planDeletion (stored r) (Just commitA) (Just commitA) @?= DeletePreRelease (ReleaseId 1) (Just $ Tag "test-a-0000000000aa") (Right $ BranchName "test/a")
        planDeletion (stored r) (Just commitA) (Just commitB) @?= DeletePreRelease (ReleaseId 1) (Just $ Tag "test-a-0000000000aa") (Left "the branch test/a stays: it moved past the build's commit")
        planDeletion (stored r) Nothing (Just commitA) @?= DeletePreRelease (ReleaseId 1) Nothing (Left "the branch test/a stays: the tag is gone, so its commit is unknown")
        planDeletion (stored r) (Just commitA) Nothing @?= DeletePreRelease (ReleaseId 1) (Just $ Tag "test-a-0000000000aa") (Left "the branch test/a is gone already")
        planDeletion (stored $ release 1 "test-a-0000000000aa" "main" PreRelease) (Just commitA) (Just commitA) @?= DeletePreRelease (ReleaseId 1) (Just $ Tag "test-a-0000000000aa") (Left "the branch main stays: not a test/ branch")
        planDeletion StoredTest {version = PackageVersion "a-0000000000aa", created = Nothing, place = InRegistry} Nothing Nothing @?= DeleteVersion (PackageVersion "a-0000000000aa")


registryOwner :: Owner
registryOwner = Owner "user01"


ghFork :: RepoRef
ghFork = RepoRef (Owner "me") (RepoName "larp")


commitA, commitB :: Sha
commitA = either (error . T.unpack) id $ mkSha "a7fa48393950d97ba6f76ae64963f8d31e2b9673"
commitB = either (error . T.unpack) id $ mkSha "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"


-- | A release of the ghFork.
release :: Integer -> T.Text -> T.Text -> Channel -> Release
release n tag target channel =
    Release
        { releaseId = ReleaseId $ fromInteger n
        , tag = Tag tag
        , target
        , title = "T"
        , body = "B"
        , author = Login "me"
        , publication = Published
        , channel
        , assets = []
        }


-- | GitHub's ghFork: two test builds (one on a test/ branch at its
-- commit, one on another), a stable release of a test tag (a decoy), and
-- a release.
ghWorld :: World
ghWorld =
    onGitHub
        emptyWorld
            { releases =
                Map.fromList
                    [
                        ( ghFork
                        ,
                            [ release 11 "test-view-age-a7fa48393950" "test/view-age" PreRelease
                            , release 12 "test-loader-0000000000bb" "test/loader" PreRelease
                            , release 13 "test-decoy-0000000000dd" "main" Stable
                            , release 14 "v1.0.0" "main" Stable
                            ]
                        )
                    ]
            , tags =
                Map.fromList
                    [ ((ghFork, Tag "test-view-age-a7fa48393950"), commitA)
                    , ((ghFork, Tag "test-loader-0000000000bb"), commitB)
                    ]
            , branches = Map.fromList [((ghFork, BranchName "test/view-age"), commitA), ((ghFork, BranchName "test/loader"), commitA)]
            }


-- | Every store effect on the fakes.
run
    :: World
    -> Eff '[RefWrites, ReleaseWrites, PackageWrites, Refs, Releases, Packages, State World, State [FakeCall]] a
    -> (a, World, [FakeCall])
run w program =
    runPureEff $
        runFake w $
            runPackagesFake $
                runReleasesFake $
                    runRefsFake $
                        runPackageWritesFake $
                            runReleaseWritesFake $
                                runRefWritesFake program
