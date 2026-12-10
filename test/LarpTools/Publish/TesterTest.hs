{- | Test builds' pure parts: the name and the version (spelled and read
back), the zip's name, the header their texts start with, their facts,
which versions a release deletes, the state's record of one, the flags'
rules for one, a clean build's judgement, and the quota's lines.
-}
module LarpTools.Publish.TesterTest
    ( tests
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Hedgehog (forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertLeft, assertNotContains, assertRight)
import LarpTools.Build (fullSha)
import LarpTools.Forge.Package (PackageVersion (..), Quota (..), QuotaLimit (..), quotaLines)
import LarpTools.Forge.Types (BranchName (..), Tag (..), mkSha, renderSha)
import LarpTools.Publish (InstallBuild (..), PublishFlags (..), flagRules, judgeBuild, parseInstallBuild)
import LarpTools.Publish.Facts (Change (..), Facts (..))
import LarpTools.Publish.Notes (Rendering (..), buildTxt, installText)
import LarpTools.Publish.NotesTest (sampleFacts, sampleRendering)
import LarpTools.Publish.PlayList (Names (..), mkStamp)
import LarpTools.Publish.State (Play (..), Shaders (..), State (..), TesterOf (..), parseState, renderState, stateNames)
import LarpTools.Publish.Step (Step (..))
import LarpTools.Publish.Tester
    ( Ancestry (..)
    , PrunePlan (..)
    , TestBuild (..)
    , TestVersion (..)
    , parseTestVersion
    , parseTesterName
    , planPrune
    , renderTestVersion
    , testHeader
    , testVersion
    , testZipName
    , testerFacts
    , testerNameText
    )
import LarpTools.Release.Sha256 (renderSha256, sha256Strict)
import LarpTools.Release.Spec (CacheLabel (..))


tests :: TestTree
tests =
    testGroup
        "Publish.Tester"
        [ testCase "a name: lowercase letters, digits and dashes, a letter or digit at each end, 32 at most" $ do
            mapM_ (\n -> assertRight (parseTesterName n) >>= (@?= n) . testerNameText) ["loop-budget", "x", "7", "a1-b2", T.replicate 32 "a"]
            assertLeft (parseTesterName "") >>= assertContains "1 to 32"
            assertLeft (parseTesterName $ T.replicate 33 "a") >>= assertContains "1 to 32"
            assertLeft (parseTesterName "Loop") >>= assertContains "lowercase"
            assertLeft (parseTesterName "loop_budget") >>= assertContains "lowercase"
            assertLeft (parseTesterName "loop budget") >>= assertContains "lowercase"
            assertLeft (parseTesterName "-loop") >>= assertContains "starts and ends"
            assertLeft (parseTesterName "loop-") >>= assertContains "starts and ends"
        , testCase "a version: NAME-<12 hex digits>, read back; others are not test versions" $ do
            name <- assertRight $ parseTesterName "loop-budget"
            let v = testVersion name (fullSha "daa02cce68b4c88f")
            renderTestVersion v @?= PackageVersion ("loop-budget-" <> T.take 12 (renderSha $ fullSha "daa02cce68b4c88f"))
            parseTestVersion (renderTestVersion v) @?= Just v
            -- Decoys: not 12 digits, uppercase, no name, a name it refuses.
            mapM_
                (\raw -> parseTestVersion (PackageVersion raw) @?= Nothing)
                ["loop-budget-daa02cce68b", "loop-budget-daa02cce68b4c", "loop-budget-DAA02CCE68B4", "daa02cce68b4", "-daa02cce68b4", "Loop-daa02cce68b4", "loop-budget-daa02cce68g4", "loop_budget-daa02cce68b4"]
        , testProperty "every name and commit's version reads back as itself" $ property $ do
            raw <- forAll $ (\c cs -> T.pack (c : cs)) <$> Gen.element alnum <*> Gen.string (Range.linear 0 30) (Gen.element $ alnum <> "-")
            hex <- forAll $ T.pack <$> Gen.string (Range.singleton 40) (Gen.element ("0123456789abcdef" :: String))
            case (parseTesterName (if T.last raw == '-' then raw <> "x" else raw), mkSha hex) of
                (Right name, Right commit) -> do
                    let v = testVersion name commit
                    parseTestVersion (renderTestVersion v) === Just v
                (name, commit) -> fail $ show (name, commit)
        , testCase "the zip's name says Linux, the test and the version" $ do
            name <- assertRight $ parseTesterName "loop-budget"
            let v = TestVersion {tester = name, commit12 = "daa02cce68b4"}
            testZipName (Tag "v1.3.1-linux-rc.3") v @?= "larp-v1.3.1-linux-rc.3-test-loop-budget-daa02cce68b4-UPDATE.zip"
            testZipName (Tag "v1.3.0") v @?= "larp-v1.3.0-linux-test-loop-budget-daa02cce68b4-UPDATE.zip"
        , testCase "BUILD.txt and INSTALL-UPDATE.txt start with the header naming the branch and commit; a release's do not" $ do
            let build = TestBuild {branch = BranchName "user01/shader-loop-budget", commit = fullSha "daa02cce"}
                header = "TEST BUILD (not a release): user01/shader-loop-budget at " <> renderSha (fullSha "daa02cce")
                tested = withTester (Just build)
            testHeader build @?= header
            take 1 (T.splitOn "\r\n" $ buildTxt tested) @?= [header]
            install <- assertRight $ installText tested
            take 2 (T.lines install) @?= [header, ""]
            -- Positive control: a release's texts carry no header.
            assertNotContains "TEST BUILD" (buildTxt sampleRendering)
            assertRight (installText sampleRendering) >>= assertNotContains "TEST BUILD"
        , testCase "a test build's facts: its commit and branch, its cache label, its own commits as one extra change" $ do
            let build = TestBuild {branch = BranchName "user01/side", commit = fullSha "51de"}
                tested = testerFacts build Full ["one", "two"] sampleFacts
            tested.commit @?= fullSha "51de"
            tested.snapshot @?= BranchName "user01/side"
            tested.cache @?= Full
            tested.changes @?= sampleFacts.changes <> [ExtraChange ("one" :| ["two"])]
            tested.release @?= sampleFacts.release
            tested.switches @?= sampleFacts.switches
            -- No commits past play: no extra change.
            let untouched = testerFacts build ProbablyNone [] sampleFacts
            untouched.changes @?= sampleFacts.changes
        , testCase "at release time: delete the versions the play holds, keep the rest with why" $ do
            let v = PackageVersion
                plan = planPrune [(v "a-000000000001", InRelease), (v "b-000000000002", NotInRelease), (v "odd", NotTestVersion), (v "c-000000000003", UnknownCommit), (v "d-000000000004", InRelease)]
            plan.deletes @?= [v "a-000000000001", v "d-000000000004"]
            map fst plan.keeps @?= [v "b-000000000002", v "odd", v "c-000000000003"]
            map snd plan.keeps @?= ["its commit is on another branch", "not a test build's version", "its commit is not in the local repository"]
            planPrune [] @?= PrunePlan [] []
        , testCase "publish.env records a test build; its names are the branch, the version and the test zip" $ do
            stamp <- assertRight $ mkStamp "20261210T120000Z"
            name <- assertRight $ parseTesterName "loop-budget"
            let tester = TesterOf {name, branch = BranchName "user01/shader-loop-budget"}
                state = State {stamp, release = Tag "v1.3.1-linux-rc.3", played = fullSha "daa02cce68b4c88f", baseCommit = fullSha "ba5e", play = PlayedExe (sha256Strict "e"), shaders = Official, update = Nothing, tester = Just tester, inputs = Nothing}
                v12 = T.take 12 (renderSha $ fullSha "daa02cce68b4c88f")
            assertRight (parseState $ renderState state) >>= (@?= state)
            assertContains "TESTER=loop-budget\n" (renderState state)
            assertContains "TESTER_BRANCH=user01/shader-loop-budget\n" (renderState state)
            let names = stateNames state
            names.snapshot @?= BranchName "user01/shader-loop-budget"
            names.zipName @?= "larp-v1.3.1-linux-rc.3-test-loop-budget-" <> v12 <> "-UPDATE.zip"
            -- Refused: half a record, a name it refuses.
            assertLeft (parseState $ T.replace "TESTER_BRANCH=user01/shader-loop-budget" "TESTER_BRANCH=" $ renderState state) >>= assertContains "go together"
            assertLeft (parseState $ T.replace "TESTER=loop-budget" "TESTER=Loop" $ renderState state) >>= assertContains "TESTER: lowercase"
            -- A release's state names its snapshot as before.
            let released = stateNames $ stateWith Nothing state
            released.zipName @?= "larp-unofficial-v1.3.1-linux-rc.3.20261210T120000Z-UPDATE.zip"
        , testCase "flags against the state: --tester names the check's test build; only a test build uploads; it has no notes, push or release" $ do
            stamp <- assertRight $ mkStamp "20261210T120000Z"
            name <- assertRight $ parseTesterName "loop-budget"
            other <- assertRight $ parseTesterName "other"
            let base = State {stamp, release = Tag "v1", played = fullSha "1", baseCommit = fullSha "2", play = PlayedExe (sha256Strict "e"), shaders = Official, update = Nothing, tester = Nothing, inputs = Nothing}
                tested = stateWith (Just TesterOf {name, branch = BranchName "b"}) base
                flags t = PublishFlags {unplayed = False, update = False, lead = Nothing, time = Nothing, dryRun = False, tester = t}
            assertLeft (flagRules PackageStep (flags $ Just name) base) >>= assertContains "--tester, but the check step ran without it"
            assertLeft (flagRules PackageStep (flags Nothing) tested) >>= assertContains "say --tester loop-budget"
            assertLeft (flagRules PackageStep (flags $ Just other) tested) >>= assertContains "say --tester loop-budget"
            assertLeft (flagRules UploadStep (flags Nothing) base) >>= assertContains "upload is a test build's step"
            mapM_ (\step -> assertLeft (flagRules step (flags $ Just name) tested) >>= assertContains "no notes, push or release") [NotesStep, PushStep, ReleaseStep]
            -- Positive controls.
            assertRight (flagRules UploadStep (flags $ Just name) tested)
            assertRight (flagRules PackageStep (flags $ Just name) tested)
            assertRight (flagRules ReleaseStep (flags Nothing) base)
        , testCase "a test build's install: clean and its exe recorded, any branch, any tree" $ do
            let sha = renderSha (fullSha "b1")
                exe = sha256Strict "exe"
                text state = T.unlines ["larp user01/side " <> sha <> " " <> state <> " - built 2026-12-10 02:18:48 EST", "bin/larp.exe SHA-256 " <> renderSha256 exe]
            good <- assertRight $ parseInstallBuild (text "clean")
            good.builtBranch @?= BranchName "user01/side"
            assertRight (judgeBuild good exe)
            dirty <- assertRight $ parseInstallBuild (text "dirty:abc")
            assertLeft (judgeBuild dirty exe) >>= assertContains "dirty:abc"
            assertLeft (judgeBuild good (sha256Strict "other")) >>= assertContains "SHA-256 is"
        , testCase "quota lines: none kept, what packages use, the rules that count them" $ do
            assertContains "keeps no quota" (T.unlines $ quotaLines Nothing)
            let q = Quota {packagesUsed = 3 * 1024 * 1024, limits = [QuotaLimit 1073741824 ["size:assets:packages:all"], QuotaLimit (-1) ["size:all"], QuotaLimit 5 ["size:repos:all"]]}
                shown = quotaLines (Just q)
            shown
                @?= [ "quota: packages use 3145728 bytes (3 MiB)"
                    , "quota: limit 1073741824 bytes (1024 MiB) (size:assets:packages:all)"
                    , "quota: no limit (size:all)"
                    ]
            quotaLines (Just q {limits = [QuotaLimit 5 ["size:git:all"]]}) @?= ["quota: packages use 3145728 bytes (3 MiB)", "quota: no rule limits packages"]
        ]
  where
    alnum = ['a' .. 'z'] <> ['0' .. '9']


-- | 'sampleRendering' with a test build (or none).
withTester :: Maybe TestBuild -> Rendering
withTester t =
    let Rendering {site, facts, testing, template, zipName, exeSha, officialZip} = sampleRendering
     in Rendering {site, facts, testing, template, zipName, exeSha, officialZip, tester = t}


-- | A state with a test build (or none).
stateWith :: Maybe TesterOf -> State -> State
stateWith t State {stamp, release, played, baseCommit, play, shaders, update, inputs} =
    State {stamp, release, played, baseCommit, play, shaders, update, tester = t, inputs}
