{- | The publish steps end to end, on a scratch larp repository (real
git, zip and disk) and the fake forge: the old publish-play.sh tests'
fixture, rebuilt here. Upstream's and the fork's git repositories are
bare repositories in the scratch folder, so a push lands there (and, as
the forge would, on the fake forge's branches), and the pull request
heads are asked of upstream's repository over git, as on the forge.
-}
module LarpTools.Publish.StepsTest
    ( tests
    ) where

import Control.Monad (forM, forM_, unless, when, (>=>))
import Data.ByteString (ByteString)
import Data.List (sort)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian)
import Effectful (Eff, IOE, liftIO, runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.State.Static.Local (State, get, modify)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, executable, getPermissions, listDirectory, setOwnerExecutable, setPermissions)
import System.Environment (getEnvironment)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (proc, readProcessStdout_, runProcess_, setEnv, setWorkingDir)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase, (@?=))

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO

import LarpTools.Archive (runArchiveProcess)
import LarpTools.Assert (assertContains, assertNotContains, assertPlainAscii)
import LarpTools.Colour (PaletteColour (..))
import LarpTools.ColourAssert (assertColoured, assertNoEscape)
import LarpTools.Fake (FakeCall (..), FakeForge, StoredVersion (..), World (..), WriteQuirk (..), assetUrl, emptyWorld, onGitHub, runDownloadsFake, runFake, runPackageWritesFake, runPackagesFake, runPullsFake, runRefWritesFake, runRefsFake, runReleaseWritesFake, runReleasesFake)
import LarpTools.Files (runFilesIO)
import LarpTools.Forge.Effect.Downloads (Downloads (..), fetchBytes, hashDownload)
import LarpTools.Forge.Effect.PackageWrites (PackageWrites (..), deletePackageVersion, putPackageFile)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites (..), createRelease, deleteAsset, deleteRelease, editRelease, uploadAsset)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (DownloadFailure (..), renderDownloadUrl)
import LarpTools.Forge.Package (PackageVersion (..), Quota (..), QuotaLimit (..))
import LarpTools.Forge.Pull (BranchHead (..), Head (..), MergeState (..), PrState (..), PullRequest (..))
import LarpTools.Forge.Release (Asset (..), AssetId (..), AssetName (..), Channel (..), NewRelease (..), Publication (..), Release (..), ReleaseId (..))
import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), HostId (..), Login (..), Owner (..), RepoRef, Sha, Tag (..), mkBaseUrl, mkSha, mkUserAgent, packagesPath, parseRepoRef, renderSha)
import LarpTools.Forge.WriteFailure (WriteFailure (..))
import LarpTools.Git (runGitProcess)
import LarpTools.Publish (PublishError (..), PublishFlags (..), PublishInput (..), PublishSettings (..), describePublishError, publishExitCode, runPublish)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.NotesTest (sampleTemplate)
import LarpTools.Publish.Numbers (NumberShift, mkNumberShift, noShift)
import LarpTools.Publish.PlayList (mkStamp)
import LarpTools.Publish.Step (Step (..))
import LarpTools.Publish.Tester (parseTesterName, testPackage)
import LarpTools.Release.Sha256 (renderSha256, renderSha256Upper, sha256Strict)
import LarpTools.Release.Spec (loadSpec)
import LarpTools.Repo (Push (..), Pushes (..), RepoWrites (..), fetchBranch, pushBranch, runRepoProcess, runRepoWritesProcess, writeInputsCommit)
import LarpTools.Styled (Styled, plainText, styledLines)


tests :: TestTree
tests =
    testGroup
        "Publish steps (scratch repository, fake forge)"
        [ testCase "all, dry run: every step; push and release print what they would do; nothing on the fork" scenarioDryRun
        , testCase "check's refusals, each before anything is made; a same-tree rebuild and a release tag base are accepted" gates
        , testCase "push and release for real: the branch on the fork at the inputs commit, the release created and read back" published
        , testCase "--unplayed: the texts say so; push and release need it said again" scenarioUnplayed
        , testCase "--update: the same tag's release gets the new zip and body; the branch only moves forward" updated
        , testCase "a shader input changed: the install's compiled shaders, text files in CRLF" builtShaders
        , testCase "a hardened branch: its PR with the fork's commits, compared from the PR's head" hardened
        , testCase "the lead: recorded by inputs, first in the notes; a stale switch stops inputs" leadAndSwitches
        , testCase "numbers as the host numbers them: as they are, or one up from 4065 on a mirror; an unshifted mirror is caught" numbers
        , testCase "--tester, dry run: a side branch's clean build packaged with the test header; no commit, ref, release or upload" testerDryRun
        , testCase "--tester: the upload, read back without the token; the URL, the source warning and the quota printed" testerUploaded
        , testCase "--tester's refusals: a dirty build, a commit not here, a version already uploaded, a branch not on play, a release's steps" testerGates
        , testCase "--tester's upload gone wrong: refused (nothing written), maybe written, or a download that differs" testerUploadFailures
        , testCase "a release deletes the test builds its play holds; keeps the rest; a failed delete only warns" releasePrunes
        , testCase "--tester on GitHub: a pre-release tagged at the pushed branch, its zip attached and read back; no registry" testerOnGitHub
        , testCase "--tester on GitHub: the branch must be on the fork at the build's commit; a test tag already there refused" testerGatesOnGitHub
        , testCase "a release on GitHub deletes the test pre-releases its play holds, with their tag and test/ branch" releasePrunesOnGitHub
        ]


------------------------------------------------------------------------
-- The scenarios

scenarioDryRun :: Assertion
scenarioDryRun = withFixture $ \fx -> do
    (printed, failure, world, calls) <- run fx (initialWorld fx) dryFlags AllSteps
    failure @?= Nothing
    assertContains ("git -C " <> T.pack fx.repo <> " push fork ") (said printed)
    assertContains "release: dry run; play-20261208T035900Z on user01/larp: not there yet (push first)" (said printed)
    [c | c@(CreatedRelease _) <- calls] @?= []
    forkRefs <- gitOut (fx.dir </> "user01/larp.git") ["for-each-ref"]
    forkRefs @?= ""
    Map.member (forkRepo, BranchName "play-20261208T035900Z") world.branches @?= False
    -- The zip: upstream's layout, the played exe, upstream's packaging,
    -- the snapshot's linux/ with its modes, LICENSE in CRLF.
    let zipPath = fx.out </> T.unpack zipName
        unpacked = fx.dir </> "unpacked"
    listing <- lines . T.unpack <$> gitText fx.dir "unzip" ["-Z1", zipPath]
    forM_ required $ \p -> unless (p `elem` listing) $ assertFailure $ "the zip lacks " <> p
    [p | p <- listing, any (`T.isSuffixOf` T.pack p) [".dll", ".pdb"]] @?= []
    runProcess_ $ proc "unzip" ["-q", zipPath, "-d", unpacked]
    BS.readFile (unpacked </> "Larp/bin/larp.exe") >>= (@?= "played-exe\n")
    BS.readFile (unpacked </> "Larp/README.txt") >>= (@?= "official README.txt\n")
    BS.readFile (unpacked </> "Larp/LICENSE.txt") >>= (@?= "GPL\r\nv3\r\n")
    getPermissions (unpacked </> "Larp/linux/run.sh") >>= (@?= True) . executable
    -- The official compiled shaders, as the base zip has them.
    BS.readFile (unpacked </> "Larp/bin/shader-replace/d.dxil") >>= (@?= "official-only\n")
    build <- T.filter (/= '\r') . TE.decodeUtf8 <$> BS.readFile (unpacked </> "Larp/BUILD.txt")
    tip <- tipOf fx
    assertContains ("Commit: " <> renderSha tip <> "\n") build
    assertContains "Shader Cache Impact: FULL vs v1.2.6-linux-rc.1\n" build
    assertContains "#600 Fix #77 (" build
    install <- TE.decodeUtf8 <$> BS.readFile (unpacked </> "INSTALL-UPDATE.txt")
    assertNotContains "](" install
    -- The notes.
    notes <- TE.decodeUtf8 <$> BS.readFile (fx.out </> "notes.md")
    let web = "file://" <> T.pack fx.dir
    assertContains ("- [#600](" <> web <> "/larpcity/larp/pulls/600) Fix [#77](" <> web <> "/larpcity/larp/issues/77) for [owner/x issue 5](https://github.com/owner/x/issues/5) (thanks bob)") notes
    assertContains ("- [#3431](" <> web <> "/larpcity/larp/pulls/3431) Two samplers\n") notes
    assertContains ("- [#700](" <> web <> "/larpcity/larp/pulls/700) Shadow fix, plus: Feat: fix for [#12](") notes
    assertContains "- extra change: lone change\n" notes
    assertContains "- [LarpCity main at " notes
    assertNotContains "pulls/800" notes
    assertNotContains "pulls/999" notes
    assertContains "If shadow detail looks wrong, try `LARP_FIX600=0`" notes
    assertNotContains "LARP_NOT_CARRIED" notes
    assertContains ("| `" <> zipName <> "` | `") notes
    zipSha <- renderSha256Upper . sha256Strict <$> BS.readFile zipPath
    assertContains zipSha notes
    -- The inputs commit: play plus the inputs folder, dated at the snapshot's time; no ref moved.
    play <- shaOf fx.repo "user01/play"
    parent <- shaOf fx.repo (renderSha tip <> "^")
    parent @?= play
    changed <- gitOut fx.repo ["diff", "--name-only", T.unpack (renderSha play), T.unpack (renderSha tip)]
    sort (T.lines changed)
        @?= map (".github/fork-release/" <>) ["INSTALL.md", "facts.json", "forge.env", "larp-tools.txt", "release.env"]
    gitOut fx.repo ["log", "-1", "--format=%s %cI", T.unpack (renderSha tip)] >>= (@?= "Release inputs for play-20261208T035900Z 2026-12-08T03:59:00Z\n")
    gitOut fx.repo ["for-each-ref", "--contains", T.unpack (renderSha tip)] >>= (@?= "")
    recorded <- gitOut fx.repo ["show", T.unpack (renderSha tip) <> ":.github/fork-release/facts.json"]
    assertContains ("\"commit\": \"" <> renderSha play <> "\"") recorded


gates :: Assertion
gates = withFixture $ \fx -> do
    let check = (\(_, e, _, _) -> e) <$> run fx (initialWorld fx) dryFlags CheckStep
        refused why = check >>= expectRefused why
    play <- shaOf fx.repo "user01/play"
    feat <- shaOf fx.repo "user01/feat"
    installBuild fx play "dirty:abc"
    refused "dirty:abc"
    installBuild fx feat "clean"
    refused "play changed since it was installed"
    -- A rebuilt commit with play's tree is play's build.
    tree <- gitOut fx.repo ["rev-parse", "user01/play^{tree}"]
    other <- gitOut fx.repo ["commit-tree", "-m", "rebuilt", T.unpack (T.strip tree)]
    installBuild fx (shaFrom (T.strip other)) "clean"
    check >>= (@?= Nothing)
    installBuild fx play "clean"
    BS.writeFile (fx.play </> "bin/larp.exe") "other-exe\n"
    refused "SHA-256 is"
    BS.writeFile (fx.play </> "bin/larp.exe") "played-exe\n"
    listText <- TIO.readFile fx.list
    let withBase b = TIO.writeFile fx.list $ T.unlines $ "# list" : ("base: " <> b) : drop 2 (T.lines listText)
    withBase "upstream/main"
    refused "release branch"
    withBase "upstream/release/linux-v9.9.9"
    refused "upstream has no release tag v9.9.9-linux"
    withBase "v1.2.6-rc.1"
    refused "not an official Linux release"
    withBase "v1.2.6-linux-rc.1"
    check >>= (@?= Nothing)
    state <- TIO.readFile (fx.out </> "publish.env")
    assertContains "TAG=unofficial-v1.2.6-linux-rc.1.20261208T035900Z\n" state
    assertContains "TITLE='Update for v1.2.6-linux-rc.1 (unofficial build, 2026-12-08)'\n" state
    withBase "upstream/release/linux-v1.2.6-rc.1"
    -- The snapshot branch or tag already on the fork.
    (_, e, _, _) <- run fx (initialWorld fx) {branches = Map.insert (forkRepo, BranchName "play-20261208T035900Z") play (initialWorld fx).branches} dryFlags CheckStep
    expectRefused "already on user01/larp: the branch play-20261208T035900Z" e
    (_, e', _, _) <- run fx (initialWorld fx) {tags = Map.insert (forkRepo, Tag "unofficial-v1.2.6-linux-rc.1.20261208T035900Z") play (initialWorld fx).tags} dryFlags CheckStep
    expectRefused "the tag unofficial-v1.2.6-linux-rc.1.20261208T035900Z" e'
    -- Upstream's release's zip built from another commit than the base's.
    mainCommit <- shaOf fx.repo "main"
    BS.writeFile (fx.dir </> "basezip/Larp/BUILD.txt") ("LarpCity v1.2.6-linux-rc.1\r\nCommit: " <> TE.encodeUtf8 (renderSha mainCommit) <> "\r\n")
    runProcess_ $ setWorkingDir (fx.dir </> "basezip") $ proc "zip" ["-q", "-r", fx.dir </> "other.zip", "Larp", "INSTALL-UPDATE.txt"]
    otherZip <- BS.readFile (fx.dir </> "other.zip")
    (_, eZip, _, _) <- run fx (worldServing fx otherZip) dryFlags CheckStep
    expectRefused ("is built from " <> renderSha mainCommit <> ", not the base's") eZip
    -- The list must be what play merged.
    appendFile fx.list "user01/extra\n"
    refused "is not what"
    TIO.writeFile fx.list listText
    -- Positive control.
    check >>= (@?= Nothing)


published :: Assertion
published = withFixture $ \fx -> do
    (_, e0, w0, _) <- run fx (initialWorld fx) dryFlags CheckStep
    e0 @?= Nothing
    (_, e1, w1, _) <- runSteps fx w0 dryFlags [InputsStep, PackageStep, NotesStep]
    e1 @?= Nothing
    let real = dryFlags {dryRun = False}
    (_, e2, _, _) <- run fx w1 real ReleaseStep
    expectRefused "run the push step first" e2
    -- notes.md edited by hand to notify someone: release refuses it.
    good <- BS.readFile (fx.out </> "notes.md")
    BS.writeFile (fx.out </> "notes.md") (good <> "thanks @someone\n")
    (_, e2', _, _) <- run fx w1 dryFlags ReleaseStep
    expectRefused "notes.md would notify upstream: contains @" e2'
    BS.writeFile (fx.out </> "notes.md") good
    (printed, e3, w3, calls) <- runSteps fx w1 real [PushStep, ReleaseStep]
    e3 @?= Nothing
    tip <- tipOf fx
    forkTip <- gitOut (fx.dir </> "user01/larp.git") ["rev-parse", "refs/heads/play-20261208T035900Z"]
    T.strip forkTip @?= renderSha tip
    length [() | CreatedRelease _ <- calls] @?= 1
    assertContains "release: published unofficial-v1.2.6-linux-rc.1.20261208T035900Z (id 87), read back and compared" (said printed)
    Map.lookup (forkRepo, Tag "unofficial-v1.2.6-linux-rc.1.20261208T035900Z") w3.tags @?= Just tip
    state <- TIO.readFile (fx.out </> "publish.env")
    assertContains "RELEASE_ID=87\n" state


scenarioUnplayed :: Assertion
scenarioUnplayed = withFixture $ \fx -> do
    let u = dryFlags {unplayed = True}
    (printed, e, w, _) <- runSteps fx (initialWorld fx) u [CheckStep, InputsStep, PackageStep, NotesStep]
    e @?= Nothing
    assertContains "(not played: --unplayed)" (said printed)
    notes <- TE.decodeUtf8 <$> BS.readFile (fx.out </> "notes.md")
    take 2 (drop 2 $ T.lines notes) @?= ["> [!WARNING]", "> **Not tested locally yet.** This build passed its automated tests and builds, but has not been run locally yet. If you want a build known to work, use the official [LarpCity v1.2.6-linux-rc.1](file://" <> T.pack fx.dir <> "/larpcity/larp/releases/tag/v1.2.6-linux-rc.1) instead. If something goes wrong, go back as described under \"Going back\" below."]
    (_, e1, _, _) <- run fx w dryFlags {dryRun = False} PushStep
    expectRefused "say --unplayed to push it as such" e1
    (_, e2, _, _) <- run fx w dryFlags {dryRun = False} ReleaseStep
    expectRefused "say --unplayed to release it as such" e2
    forkRefs <- gitOut (fx.dir </> "user01/larp.git") ["for-each-ref"]
    forkRefs @?= ""
    (_, e3, _, _) <- runSteps fx w u {dryRun = False} [PushStep, ReleaseStep]
    e3 @?= Nothing


updated :: Assertion
updated = withFixture $ \fx -> do
    let real = dryFlags {dryRun = False}
    (_, e0, w0, _) <- run fx (initialWorld fx) real AllSteps
    e0 @?= Nothing
    c1 <- tipOf fx
    -- A new release of the same snapshot is refused; --update goes on.
    (_, e1, _, _) <- run fx w0 real CheckStep
    expectRefused "already on user01/larp" e1
    -- The tag on a sibling of the branch's commit (same tree): not on the branch.
    sibling <- gitOut fx.repo ["commit-tree", "-p", T.unpack (renderSha c1) <> "^", "-m", "sibling", T.unpack (renderSha c1) <> "^{tree}"]
    let offBranch = w0 {tags = Map.insert (forkRepo, Tag "unofficial-v1.2.6-linux-rc.1.20261208T035900Z") (shaFrom $ T.strip sibling) w0.tags}
    (_, eSib, _, _) <- run fx offBranch real {update = True} CheckStep
    expectRefused "is not on the snapshot branch play-20261208T035900Z" eSib
    let up = real {update = True}
    (printed, e2, w2, _) <- runSteps fx w0 up [CheckStep, InputsStep, PackageStep, NotesStep]
    e2 @?= Nothing
    assertContains "check: --update: release 87" (said printed)
    c2 <- tipOf fx
    parent <- shaOf fx.repo (renderSha c2 <> "^")
    parent @?= c1
    gitOut fx.repo ["log", "-1", "--format=%s", T.unpack (renderSha c2)] >>= (@?= "Release inputs for play-20261208T035900Z (update)\n")
    (_, e3, _, _) <- run fx w2 real PushStep
    expectRefused "say --update to push it as such" e3
    (printed', e4, w4, calls) <- runSteps fx w2 up [PushStep, ReleaseStep]
    e4 @?= Nothing
    assertContains "release: updated unofficial-v1.2.6-linux-rc.1.20261208T035900Z (id 87): new asset 4, old asset(s) 3 deleted" (said printed')
    [() | DeletedAsset _ (AssetId 3) <- calls] @?= [()]
    Map.lookup (forkRepo, Tag "unofficial-v1.2.6-linux-rc.1.20261208T035900Z") w4.tags @?= Just c1
    gitOut (fx.dir </> "user01/larp.git") ["rev-parse", "refs/heads/play-20261208T035900Z"] >>= (@?= renderSha c2) . T.strip
    -- The branch moved on with play's tree changed: no update.
    moved <- gitOut fx.repo ["commit-tree", "-p", T.unpack (renderSha c2), "-m", "more", "root^{tree}"]
    let w5 = w4 {branches = Map.insert (forkRepo, BranchName "play-20261208T035900Z") (shaFrom $ T.strip moved) w4.branches}
    (_, e5, _, _) <- run fx w5 up CheckStep
    expectRefused "is not the tree of play-20261208T035900Z" e5


builtShaders :: Assertion
builtShaders = withFixtureWith (Just "shaders/replace/0123456789abcdef.compute.views") $ \fx -> do
    (printed, e, _, _) <- runSteps fx (initialWorld fx) dryFlags [CheckStep, InputsStep, PackageStep]
    e @?= Nothing
    assertContains "; built compiled shaders" (said printed)
    let unpacked = fx.dir </> "unpacked"
    runProcess_ $ proc "unzip" ["-q", fx.out </> T.unpack zipName, "-d", unpacked]
    BS.readFile (unpacked </> "Larp/bin/shader-replace/c.interface") >>= (@?= "c1\r\nc2\r\n")
    BS.readFile (unpacked </> "Larp/bin/shader-replace/a.dxil") >>= (@?= "a\n")
    doesFileExist (unpacked </> "Larp/bin/shader-replace/d.dxil") >>= (@?= False)
    BS.readFile (fx.play </> "bin/shader-replace/c.interface") >>= (@?= "c1\nc2\n")


hardened :: Assertion
hardened = withFixture $ \fx -> do
    let g = git fx.repo
    g ["switch", "-q", "-c", "user01/harden-600", "pr600"]
    writeFile (fx.repo </> "h1") "h1\n" >> g ["add", "h1"] >> g ["commit", "-q", "-m", "harden one"]
    writeFile (fx.repo </> "h2") "h2\n" >> g ["add", "h2"] >> g ["commit", "-q", "-m", "harden two"]
    g ["push", "-q", "origin", "user01/harden-600"]
    g ["fetch", "-q", "origin"]
    rebuildPlay fx ["upstream/main", "origin/user01/harden-600", "user01/lone"]
    (_, e, _, _) <- runSteps fx (initialWorld fx) dryFlags [CheckStep, InputsStep]
    e @?= Nothing
    facts <- TIO.readFile (fx.out </> "facts.json")
    prHead <- shaOf fx.repo "pr600"
    hard <- shaOf fx.repo "user01/harden-600"
    assertContains "\"hardening\": 2" facts
    assertContains ("\"from\": \"" <> renderSha prHead <> "\"") facts
    assertContains ("\"to\": \"" <> renderSha hard <> "\"") facts
    -- Without the PR's local ref: refused.
    g ["update-ref", "-d", "refs/remotes/upstream-pr/600"]
    (_, e', _, _) <- runSteps fx (initialWorld fx) dryFlags [CheckStep, InputsStep]
    expectRefused "no local upstream-pr/600 ref for user01/harden-600" e'


leadAndSwitches :: Assertion
leadAndSwitches = withFixture $ \fx -> do
    let lead = fx.dir </> "lead-src.md"
    writeFile lead "**Fixes a hang.** It froze and crashed.\n\nCheck `journalctl -k` and report back.\n"
    (_, e, _, _) <- runSteps fx (initialWorld fx) dryFlags {lead = Just lead} [CheckStep, InputsStep, PackageStep, NotesStep]
    e @?= Nothing
    notes <- T.lines . TE.decodeUtf8 <$> BS.readFile (fx.out </> "notes.md")
    take 4 (drop 2 notes) @?= ["**Fixes a hang.** It froze and crashed.", "", "Check `journalctl -k` and report back.", ""]
    tip <- tipOf fx
    gitOut fx.repo ["show", T.unpack (renderSha tip) <> ":.github/fork-release/lead.md"] >>= assertContains "**Fixes a hang.**"
    -- The notes take the recorded lead, not a later one.
    writeFile lead "other\n"
    (_, e2, _, _) <- run fx (initialWorld fx) dryFlags NotesStep
    e2 @?= Nothing
    BS.readFile (fx.out </> "notes.md") >>= assertNotContains "other" . TE.decodeUtf8
    -- A missing lead, a blank one, one that would notify: refused at inputs.
    forM_
        [ ("missing", Nothing, "--lead names no file")
        , ("blank", Just "\n  \n", "is blank")
        , ("notify", Just "see #12\n", "would notify upstream")
        , ("game", Just "The game froze.\n", "the lead says \"game\"")
        , ("person", Just "We fixed it.\n", "the lead speaks in the first person (We)")
        ]
        $ \(name, body, why) -> do
            let path = fx.dir </> name
            mapM_ (writeFile path) body
            (_, e3, _, _) <- run fx (initialWorld fx) dryFlags {lead = Just path} InputsStep
            expectRefused why e3
    -- A stale switch: its variable is not in play.
    writeFile fx.switches "undo 600 LARP_GONE=0 | the shadows\n"
    (_, e4, _, _) <- run fx (initialWorld fx) dryFlags InputsStep
    expectRefused "LARP_GONE is not in" e4


numbers :: Assertion
numbers = withFixture $ \fx -> do
    let g = git fx.repo
        write path text = writeFile (fx.repo </> path) text >> g ["add", path]
    prs <- forM [4064, 4065, 4887 :: Int] $ \n -> do
        g ["switch", "-q", "-c", "pr" <> show n, "root"]
        write ("pr" <> show n) ("LARP_PR" <> show n <> " switch\n")
        g ["commit", "-q", "-m", "pr " <> show n]
        shaOf fx.repo ("pr" <> T.pack (show n))
    g ["update-ref", "refs/remotes/upstream-pr/4064", "pr4064"]
    g ["update-ref", "refs/remotes/upstream-pr/4887", "pr4887"]
    g ["branch", "user01/plain", "pr4065"]
    g ["push", "-q", "origin", "user01/plain"]
    g ["switch", "-q", "-c", "user01/harden-4887", "pr4887"]
    write "h4887" "h\n" >> g ["commit", "-q", "-m", "harden 4887"]
    g ["push", "-q", "origin", "user01/harden-4887"]
    g ["fetch", "-q", "origin"]
    g ["switch", "-q", "-c", "user01/note", "root"]
    write "note" "note\n" >> g ["commit", "-q", "-m", "Note: fix for #4070, not owner/x#4100"]
    rebuildPlay fx ["upstream-pr/4064", "origin/user01/plain", "origin/user01/harden-4887", "user01/note"]
    writeFile fx.switches "undo 4887 LARP_PR4887=0 | the host\n"
    let (p4064, p4065, p4887) = case prs of
            [a, b, c] -> (a, b, c)
            _ -> error "three"
        web = "file://" <> T.pack fx.dir <> "/larpcity/larp"
        withPulls ps = (initialWorld fx) {pulls = Map.fromList [(upstreamRepo, ps)]}
        identity = withPulls [pullOf 4064 "Edge (fixes #4064)" "alice/edge" p4064, pullOf 4065 "Plain (see #4080)" "carol/plain" p4065, pullOf 4887 "Host abort" "user01/host-abort" p4887]
        mirror =
            withPulls
                [ pullOf 4064 "Edge (fixes #4064)" "github-bot/gh-4064" p4064
                , pullOf 4065 "Wrong one" "someone/branch" p4065
                , pullOf 4066 "Plain (see #4080)" "github-bot/gh-4065" p4065
                , pullOf 4887 "Wrong one" "github-bot/gh-4886" p4887
                , pullOf 4888 "Host abort" "github-bot/gh-4887" p4887
                ]
        notesOf shift world = do
            g ["push", "-q", "upstream", "pr4065:refs/pull/" <> (if shift == noShift then "4065" else "4066") <> "/head"]
            (_, e, _, calls) <- runShiftedSteps shift fx world dryFlags [CheckStep, InputsStep, PackageStep, NotesStep]
            e @?= Nothing
            notes <- TIO.readFile (fx.out </> "notes.md")
            pure (notes, calls)
    (same, _) <- notesOf noShift identity
    assertContains ("- [#4064](" <> web <> "/pulls/4064) Edge (fixes [#4064](" <> web <> "/issues/4064))\n") same
    assertContains ("- [#4065](" <> web <> "/pulls/4065) Plain (see [#4080](" <> web <> "/issues/4080))\n") same
    assertContains ("- [#4887](" <> web <> "/pulls/4887) Host abort, with hardening from this fork ([1 commit](") same
    assertContains ("- extra change: Note: fix for [#4070](" <> web <> "/issues/4070), not [owner/x issue 4100](https://github.com/owner/x/issues/4100)\n") same
    assertContains ("the cause is [#4887](" <> web <> "/pulls/4887).") same
    let shifted = either error id $ mkNumberShift 4065 1
    g ["push", "-q", "upstream", ":refs/pull/4065/head"]
    (moved, calls) <- notesOf shifted mirror
    assertContains ("- [#4064](" <> web <> "/pulls/4064) Edge (fixes [#4064](" <> web <> "/issues/4064))\n") moved
    assertContains ("- [#4066](" <> web <> "/pulls/4066) Plain (see [#4081](" <> web <> "/issues/4081))\n") moved
    assertContains ("- [#4888](" <> web <> "/pulls/4888) Host abort, with hardening from this fork ([1 commit](") moved
    assertContains ("- extra change: Note: fix for [#4071](" <> web <> "/issues/4071), not [owner/x issue 4100](https://github.com/owner/x/issues/4100)\n") moved
    assertContains ("the cause is [#4888](" <> web <> "/pulls/4888).") moved
    mapM_ (`assertNotContains` moved) ["pulls/4065", "pulls/4887", "issues/4080", "issues/4070", "Wrong one"]
    [n | GotPull (ForgeNumber n) <- calls, n `elem` [4065, 4887]] @?= []
    -- A mirror read without its shift: the head labels give it away.
    (_, e, _, _) <- runShiftedSteps noShift fx mirror dryFlags [CheckStep, InputsStep]
    expectRefused "mirrors another" e
  where
    pullOf n title label headSha =
        PullRequest
            { number = ForgeNumber n
            , title
            , body = ""
            , author = Login (T.takeWhile (/= '/') label)
            , state = Open
            , draft = False
            , head = FrozenImport headSha
            , headLabel = label
            , baseRef = BranchName "main"
            , locked = False
            , mergeable = MergesCleanly
            , requestedReviewers = []
            , labels = []
            , url = ""
            }


------------------------------------------------------------------------
-- Test builds

testerDryRun :: Assertion
testerDryRun = withFixture $ \fx -> do
    side <- sideBranch fx
    refsBefore <- gitOut fx.repo ["for-each-ref"]
    (printed, failure, world, calls) <- run fx (initialWorld fx) testerFlags AllSteps
    failure @?= Nothing
    let out = said printed
        version = "side-" <> T.take 12 (renderSha side)
        zip' = "larp-v1.2.6-linux-rc.1-test-" <> version <> "-UPDATE.zip"
    play <- shaOf fx.repo "user01/play"
    assertContains ("check: OK: test build " <> version <> " of user01/side at " <> renderSha side <> " (a clean build); on play at " <> T.take 12 (renderSha play)) out
    assertContains "inputs: test build of user01/side" out
    assertContains "1 commit(s) past it; no inputs commit" out
    assertContains ("package: " <> T.pack (fx.out </> T.unpack zip')) out
    assertContains ("upload: dry run; without --dry-run it uploads " <> zip' <> " (") out
    assertContains ("as larp-test " <> version <> " of user01, downloads https://forge.test/api/packages/user01/generic/larp-test/" <> version <> "/" <> zip' <> " without the token") out
    assertContains "upload: WARN: user01/larp has no branch user01/side" out
    assertContains "upload: quota: the host keeps no quota" out
    -- No notes, push or release ran; nothing was uploaded; no ref or
    -- inputs commit was made.
    assertNotContains "notes:" out
    [c | c@(PutPackage {}) <- calls] @?= []
    [c | c@(CreatedRelease _) <- calls] @?= []
    world.packages @?= Map.empty
    gitOut fx.repo ["for-each-ref"] >>= (@?= refsBefore)
    state <- TIO.readFile (fx.out </> "publish.env")
    assertContains ("COMMIT=" <> renderSha side <> "\n") state
    assertContains "TESTER=side\n" state
    -- The zip: the release's layout, the side build's exe, the texts
    -- headed as a test build, naming the side commit and its change.
    let unpacked = fx.dir </> "unpacked"
    runProcess_ $ proc "unzip" ["-q", fx.out </> T.unpack zip', "-d", unpacked]
    listing <- lines . T.unpack <$> gitText fx.dir "unzip" ["-Z1", fx.out </> T.unpack zip']
    forM_ required $ \p -> unless (p `elem` listing) $ assertFailure $ "the zip lacks " <> p
    BS.readFile (unpacked </> "Larp/bin/larp.exe") >>= (@?= "played-exe\n")
    build <- TE.decodeUtf8 <$> BS.readFile (unpacked </> "Larp/BUILD.txt")
    take 1 (T.splitOn "\r\n" build) @?= ["TEST BUILD (not a release): user01/side at " <> renderSha side]
    assertContains ("Commit: " <> renderSha side <> "\r\n") build
    assertContains "Branch: user01/side\r\n" build
    assertContains "extra change: side change" build
    assertContains "#600 Fix #77" build
    install <- TE.decodeUtf8 <$> BS.readFile (unpacked </> "INSTALL-UPDATE.txt")
    take 2 (T.lines install) @?= ["TEST BUILD (not a release): user01/side at " <> renderSha side, ""]


testerUploaded :: Assertion
testerUploaded = withFixture $ \fx -> do
    side <- sideBranch fx
    let version = "side-" <> T.take 12 (renderSha side)
        zip' = "larp-v1.2.6-linux-rc.1-test-" <> version <> "-UPDATE.zip"
        url = "https://forge.test/api/packages/user01/generic/larp-test/" <> version <> "/" <> zip'
        quota = Quota {packagesUsed = 2048, limits = [QuotaLimit 1048576 ["size:assets:packages:all"]]}
        world0 = (initialWorld fx) {branches = Map.fromList [((forkRepo, BranchName "user01/side"), side)], quota = Right quota}
    (printed, failure, world, calls) <- run fx world0 testerFlags {dryRun = False} AllSteps
    failure @?= Nothing
    let out = said printed
    zipBytes <- BS.readFile (fx.out </> T.unpack zip')
    [c | c@(PutPackage {}) <- calls] @?= [PutPackage testPackage (PackageVersion version) zip']
    -- Read back by its public URL, after the upload.
    [() | Downloaded u <- calls, u == url] @?= [()]
    Map.lookup url world.downloads @?= Just zipBytes
    [v.version | v <- Map.findWithDefault [] (Owner "user01", testPackage) world.packages] @?= [PackageVersion version]
    assertContains ("upload: larp-test " <> version <> " (" <> T.pack (show $ BS.length zipBytes) <> " bytes) is in user01's package registry") out
    assertContains ("upload: read back without the token: SHA-256 " <> renderSha256 (sha256Strict zipBytes) <> " matches the zip") out
    assertContains ("upload: download: " <> url <> "\n") out
    assertContains ("upload: source: user01/side is on user01/larp at the build's commit: file://" <> T.pack fx.dir <> "/user01/larp/src/branch/user01/side") out
    assertContains "upload: quota: packages use 2048 bytes (0 MiB)\nupload: quota: limit 1048576 bytes (1 MiB) (size:assets:packages:all)\n" out
    assertContains ("upload: larp-test holds 1 version(s): " <> version) out
    -- The fork's branch elsewhere: a warning, not a refusal.
    (printed', failure', _, _) <- runSteps fx world0 {branches = Map.fromList [((forkRepo, BranchName "user01/side"), fx.other)]} testerFlags [CheckStep, InputsStep, PackageStep, UploadStep]
    failure' @?= Nothing
    assertContains ("upload: WARN: user01/larp has user01/side at " <> renderSha fx.other <> ", not the build's " <> renderSha side) (said printed')
    -- The branch unreadable (the host challenges /branches/ reads): a
    -- warning; the upload stands.
    let challenged = world0 {failOn = \case GotBranchCommit _ -> Just (ChallengeBlocked $ HostId "test"); _ -> Nothing}
    (printed'', failure'', world'', _) <- runSteps fx challenged testerFlags {dryRun = False} [CheckStep, InputsStep, PackageStep, UploadStep]
    failure'' @?= Nothing
    assertContains "upload: WARN: cannot read user01/side on user01/larp (Cloudflare challenged" (said printed'')
    [x.version | x <- Map.findWithDefault [] (Owner "user01", testPackage) world''.packages] @?= [PackageVersion version]


testerOnGitHub :: Assertion
testerOnGitHub = withFixture $ \fx -> do
    side <- sideBranch fx
    let version = "side-" <> T.take 12 (renderSha side)
        zip' = "larp-v1.2.6-linux-rc.1-test-" <> version <> "-UPDATE.zip"
        tag = Tag $ "test-" <> version
        world0 = onGitHub (initialWorld fx) {branches = Map.insert (forkRepo, BranchName "user01/side") side (initialWorld fx).branches}
    -- dry: what it would make, nothing made
    (printedDry, eDry, _, callsDry) <- run fx world0 testerFlags AllSteps
    eDry @?= Nothing
    assertContains ("upload: dry run; without --dry-run it makes the pre-release test-" <> version <> " on user01/larp, tagged at user01/side, attaches " <> zip') (said printedDry)
    [() | CreatedRelease _ <- callsDry] @?= []
    -- for real
    (printed, failure, world, calls) <- run fx world0 testerFlags {dryRun = False} AllSteps
    failure @?= Nothing
    let out = said printed
    zipBytes <- BS.readFile (fx.out </> T.unpack zip')
    case [n | CreatedRelease n <- calls] of
        [new] -> do
            (new.tag, new.target, new.channel) @?= (tag, BranchName "user01/side", PreRelease)
            new.title @?= "Test build: side on the play stack, " <> T.take 8 (renderSha side)
            assertContains "**Test build, not a release.** An unofficial LarpCity build for Linux/Proton: v1.2.6-linux-rc.1 plus the changes in `Larp/BUILD.txt`, built from user01/side at " new.body
            assertContains ("Source: file://" <> T.pack fx.dir <> "/user01/larp/tree/user01/side (" <> T.take 8 (renderSha side) <> ").") new.body
        other -> assertFailure $ "expected one pre-release, got " <> show other
    [n | UploadedAsset _ n <- calls] @?= [AssetName zip']
    [() | PutPackage {} <- calls] @?= []
    [() | AskedQuota <- calls] @?= []
    let url = assetUrl forkRepo tag (AssetName zip')
    [() | Downloaded u <- calls, u == url] @?= [()]
    Map.lookup url world.downloads @?= Just zipBytes
    assertContains ("upload: the pre-release test-" <> version <> " (" <> T.pack (show $ BS.length zipBytes) <> " bytes) is on user01/larp, tagged at user01/side") out
    assertContains ("upload: download: " <> url <> "\n") out
    assertContains "upload: quota: GitHub keeps none for release assets" out
    assertContains ("upload: user01/larp's test pre-releases holds 1 version(s): " <> version) out


testerGatesOnGitHub :: Assertion
testerGatesOnGitHub = withFixture $ \fx -> do
    side <- sideBranch fx
    let version = "side-" <> T.take 12 (renderSha side)
        steps w = runSteps fx w testerFlags {dryRun = False} [CheckStep, InputsStep, PackageStep, UploadStep]
        pushed = onGitHub (initialWorld fx) {branches = Map.insert (forkRepo, BranchName "user01/side") side (initialWorld fx).branches}
    -- not pushed: refused before anything is made
    (_, eGone, _, callsGone) <- steps (onGitHub $ initialWorld fx)
    expectRefused "user01/larp has no branch user01/side: push it first (git push fork user01/side; the tag is made at its tip)" eGone
    [() | CreatedRelease _ <- callsGone] @?= []
    -- pushed elsewhere: refused
    (_, eMoved, _, callsMoved) <- steps pushed {branches = Map.fromList [((forkRepo, BranchName "user01/side"), fx.other)]}
    expectRefused ("user01/larp has user01/side at " <> renderSha fx.other <> ", not the build's " <> renderSha side) eMoved
    [() | CreatedRelease _ <- callsMoved] @?= []
    -- a release of the test tag already there: refused at check
    let there = pushed {releases = Map.insert forkRepo [preRelease 70 ("test-" <> version) "user01/side"] pushed.releases}
    (_, eThere, _, _) <- run fx there testerFlags CheckStep
    expectRefused ("the pre-release test-" <> version <> " is already in user01/larp: remove it first (larp-tools package rm " <> version <> ")") eThere
    -- positive control: pushed at the commit, nothing there
    (_, eOk, _, callsOk) <- steps pushed
    eOk @?= Nothing
    length [() | CreatedRelease _ <- callsOk] @?= 1


releasePrunesOnGitHub :: Assertion
releasePrunesOnGitHub = withFixture $ \fx -> do
    side <- sideBranch fx
    play <- shaOf fx.repo "user01/play"
    installBuild fx play "clean"
    let inPlay = "old-" <> T.take 12 (renderSha fx.pr600)
        onSide = "side-" <> T.take 12 (renderSha side)
        world0 =
            (onGitHub base0)
                { releases = Map.insert forkRepo [preRelease 70 ("test-" <> inPlay) "test/old", preRelease 71 ("test-" <> onSide) "test/side"] base0.releases
                , tags = Map.fromList [((forkRepo, Tag $ "test-" <> inPlay), fx.pr600), ((forkRepo, Tag $ "test-" <> onSide), side)] <> base0.tags
                , branches = Map.fromList [((forkRepo, BranchName "test/old"), fx.pr600), ((forkRepo, BranchName "test/side"), side)] <> base0.branches
                }
        base0 = initialWorld fx
    (printedDry, eDry, wDry, _) <- run fx world0 dryFlags AllSteps
    eDry @?= Nothing
    assertContains ("release: dry run; it deletes the test build the pre-release test-" <> inPlay <> ", the tag test-" <> inPlay <> ", the branch test/old (its commit is in this play)") (said printedDry)
    assertContains ("release: test build the pre-release test-" <> onSide <> " stays: its commit is on another branch") (said printedDry)
    (printed, e, w, calls) <- run fx wDry dryFlags {dryRun = False} AllSteps
    e @?= Nothing
    [r | DeletedRelease r <- calls] @?= [ReleaseId 70]
    [t | DeletedTag t <- calls] @?= [Tag $ "test-" <> inPlay]
    [b | DeletedBranch b <- calls] @?= [BranchName "test/old"]
    Map.member (forkRepo, BranchName "test/side") w.branches @?= True
    [r.tag | r <- Map.findWithDefault [] forkRepo w.releases, r.channel == PreRelease] @?= [Tag $ "test-" <> onSide]
    assertContains ("release: deleted the test build the pre-release test-" <> inPlay <> " (its commit is in this play)\nrelease: deleted the tag test-" <> inPlay <> "\nrelease: deleted the branch test/old") (said printed)


-- | A test build's pre-release on the fork.
preRelease :: Integer -> Text -> Text -> Release
preRelease n tag target =
    Release
        { releaseId = ReleaseId $ fromInteger n
        , tag = Tag tag
        , target
        , title = "Test build"
        , body = "B"
        , author = Login "user01"
        , publication = Published
        , channel = PreRelease
        , assets = []
        }


testerGates :: Assertion
testerGates = withFixture $ \fx -> do
    side <- sideBranch fx
    let check world = (\(_, e, _, _) -> e) <$> run fx world testerFlags CheckStep
        version = PackageVersion $ "side-" <> T.take 12 (renderSha side)
    installBuildOf fx "user01/side" side "dirty:abc"
    check (initialWorld fx) >>= expectRefused "dirty:abc"
    -- A commit the repository does not have.
    installBuildOf fx "user01/gone" (shaFrom "0123456789abcdef0123456789abcdef01234567") "clean"
    check (initialWorld fx) >>= expectRefused "is not in"
    -- The version already uploaded.
    installBuildOf fx "user01/side" side "clean"
    let uploaded = (initialWorld fx) {packages = Map.fromList [((Owner "user01", testPackage), [StoredVersion {version, created = UTCTime (fromGregorian 2026 12 9) 0, stored = []}])]}
    check uploaded >>= expectRefused ("larp-test " <> version.unPackageVersion <> " is already in user01's package registry: remove it first (larp-tools package rm")
    -- A branch off an older play, which the list does not describe.
    git fx.repo ["switch", "-q", "-c", "user01/early", "user01/play~4"]
    writeFile (fx.repo </> "early") "early\n"
    git fx.repo ["add", "early"]
    git fx.repo ["commit", "-q", "-m", "early change"]
    git fx.repo ["switch", "-q", "user01/play"]
    early <- shaOf fx.repo "user01/early"
    installBuildOf fx "user01/early" early "clean"
    check (initialWorld fx) >>= expectRefused "does not describe user01/play at "
    check (initialWorld fx) >>= expectRefused ", where user01/early leaves it: "
    -- One not on the base release at all.
    lone <- shaOf fx.repo "user01/lone"
    installBuildOf fx "user01/lone" lone "clean"
    check (initialWorld fx) >>= expectRefused "user01/lone does not contain v1.2.6-linux-rc.1"
    -- Positive control, then the steps a test build does not have, and
    -- the upload a release does not have.
    installBuildOf fx "user01/side" side "clean"
    check (initialWorld fx) >>= (@?= Nothing)
    forM_ [NotesStep, PushStep, ReleaseStep] $ \step -> do
        (_, e, _, _) <- run fx (initialWorld fx) testerFlags step
        expectRefused "a test build has no notes, push or release step" e
    (_, eNoName, _, _) <- run fx (initialWorld fx) dryFlags PackageStep
    expectRefused "say --tester side" eNoName
    play <- shaOf fx.repo "user01/play"
    installBuild fx play "clean"
    (_, eRelease, _, _) <- run fx (initialWorld fx) dryFlags CheckStep
    eRelease @?= Nothing
    (_, eUpload, _, _) <- run fx (initialWorld fx) dryFlags UploadStep
    expectRefused "upload is a test build's step" eUpload


testerUploadFailures :: Assertion
testerUploadFailures = withFixture $ \fx -> do
    _ <- sideBranch fx
    (_, e0, w0, _) <- runSteps fx (initialWorld fx) testerFlags [CheckStep, InputsStep, PackageStep]
    e0 @?= Nothing
    let real = testerFlags {dryRun = False}
        failingPut failure = w0 {failOn = \case PutPackage {} -> Just failure; _ -> Nothing}
        path = packagesPath ["user01"]
    (_, eRejected, wRejected, _) <- run fx (failingPut $ Rejected path 409 "exists") real UploadStep
    case eRejected of
        Just e@(UploadFailed (NotWritten _)) -> publishExitCode e @?= 1
        other -> assertFailure $ "expected a refused upload, got " <> show other
    wRejected.packages @?= Map.empty
    (_, eMaybe, _, _) <- run fx (failingPut $ ServerError path 502) real UploadStep
    case eMaybe of
        Just e@(UploadFailed (MaybeWritten _)) -> publishExitCode e @?= 5
        other -> assertFailure $ "expected an upload that may have happened, got " <> show other
    (_, eCorrupt, _, _) <- run fx w0 {quirks = [CorruptUploads "x"]} real UploadStep
    case eCorrupt of
        Just e@(UploadedWrong why) -> do
            publishExitCode e @?= 5
            assertContains "serves SHA-256" why
            assertContains "larp-tools package rm side-" why
        other -> assertFailure $ "expected an upload that reads back wrong, got " <> show other
    -- Positive control.
    (_, eOk, _, _) <- run fx w0 real UploadStep
    eOk @?= Nothing


releasePrunes :: Assertion
releasePrunes = withFixture $ \fx -> do
    side <- sideBranch fx
    play <- shaOf fx.repo "user01/play"
    installBuild fx play "clean"
    let v = PackageVersion
        inPlay = "old-" <> T.take 12 (renderSha fx.pr600)
        atPlay = "play-" <> T.take 12 (renderSha play)
        onSide = "side-" <> T.take 12 (renderSha side)
        stored' name = StoredVersion {version = v name, created = UTCTime (fromGregorian 2026 12 9) 0, stored = []}
        world0 = (initialWorld fx) {packages = Map.fromList [((Owner "user01", testPackage), map stored' [onSide, inPlay, "odd", atPlay, "gone-0123456789ab"])]}
        real = dryFlags {dryRun = False}
    -- Dry: the plan, nothing deleted.
    (printedDry, eDry, wDry, _) <- run fx world0 dryFlags AllSteps
    eDry @?= Nothing
    let dry = said printedDry
    assertContains ("release: dry run; it deletes the test build larp-test " <> inPlay <> " (its commit is in this play)") dry
    assertContains ("release: dry run; it deletes the test build larp-test " <> atPlay) dry
    assertContains ("release: test build larp-test " <> onSide <> " stays: its commit is on another branch") dry
    assertContains "release: test build larp-test odd stays: not a test build's version" dry
    assertContains "release: test build larp-test gone-0123456789ab stays: its commit is not in the local repository" dry
    wDry.packages @?= world0.packages
    -- For real: the two the play holds are deleted, the rest kept.
    (printed, e, w, calls) <- run fx wDry real AllSteps
    e @?= Nothing
    [c | c@(DeletedPackageVersion {}) <- calls] @?= [DeletedPackageVersion testPackage (v inPlay), DeletedPackageVersion testPackage (v atPlay)]
    [x.version | x <- Map.findWithDefault [] (Owner "user01", testPackage) w.packages] @?= map v [onSide, "odd", "gone-0123456789ab"]
    assertContains ("release: deleted the test build larp-test " <> inPlay) (said printed)
    -- A failed delete warns; the release stands.
    withFixture $ \fx2 -> do
        play2 <- shaOf fx2.repo "user01/play"
        let only = "play-" <> T.take 12 (renderSha play2)
            world2 =
                (initialWorld fx2)
                    { packages = Map.fromList [((Owner "user01", testPackage), [stored' only])]
                    , failOn = \case DeletedPackageVersion {} -> Just (ServerError (packagesPath ["user01"]) 500); _ -> Nothing
                    }
        (printed2, e2, _, calls2) <- run fx2 world2 real AllSteps
        e2 @?= Nothing
        length [() | CreatedRelease _ <- calls2] @?= 1
        assertContains ("release: WARN: cannot delete the test build larp-test " <> only <> ": ") (said printed2)
        assertContains ("remove it by hand (larp-tools package rm " <> only <> ")") (said printed2)
        -- With colour forced on, the warning is yellow; the files the run
        -- wrote (the notes, the state) have no escape in them.
        assertColoured Yellow "WARN" $ styledLines printed2
        written <- filter (not . (".zip" `T.isSuffixOf`) . T.pack) <$> filesUnder fx2.out
        assertContains "notes.md" $ T.pack $ show written
        forM_ written $ BS.readFile >=> (assertNoEscape . TE.decodeUtf8Lenient)


-- | Every file under a folder, at any depth.
filesUnder :: FilePath -> IO [FilePath]
filesUnder dir = do
    names <- listDirectory dir
    fmap concat $ forM names $ \name -> do
        let path = dir </> name
        isDir <- doesDirectoryExist path
        if isDir then filesUnder path else pure [path]


-- | A branch on top of play with one change, its clean build installed.
sideBranch :: Fx -> IO Sha
sideBranch fx = do
    let g = git fx.repo
    g ["switch", "-q", "-c", "user01/side", "user01/play"]
    writeFile (fx.repo </> "side") "side\n"
    g ["add", "side"]
    g ["commit", "-q", "-m", "side change"]
    g ["switch", "-q", "user01/play"]
    side <- shaOf fx.repo "user01/side"
    installBuildOf fx "user01/side" side "clean"
    pure side


-- | A dry run of the test build @side@.
testerFlags :: PublishFlags
testerFlags = dryFlags {tester = either (error . T.unpack) Just $ parseTesterName "side"}


------------------------------------------------------------------------
-- The fixture

-- | The scratch folder and what is in it.
data Fx = Fx
    { dir :: FilePath
    , repo :: FilePath
    , play :: FilePath
    , list :: FilePath
    , switches :: FilePath
    , template :: FilePath
    , out :: FilePath
    , baseZip :: ByteString
    , tagCommit :: Sha
    , pr600 :: Sha
    , pr700 :: Sha
    , other :: Sha
    }


withFixture :: (Fx -> IO ()) -> IO ()
withFixture = withFixtureWith Nothing


-- | mk_pub's fixture; the path, if any, is a shader input user01/lone
-- also changes.
withFixtureWith :: Maybe FilePath -> (Fx -> IO ()) -> IO ()
withFixtureWith shaderChange body = withSystemTempDirectory "publish" $ \dir -> do
    let repo = dir </> "repo"
        g = git repo
        write path text = createDirectoryIfMissing True (takeDirectory (repo </> path)) >> writeFile (repo </> path) text
        commit message = g ["add", "-A"] >> g ["commit", "-q", "-m", message]
    git dir ["init", "-q", "--bare", "larpcity/larp.git"]
    git dir ["init", "-q", "--bare", "user01/larp.git"]
    git dir ["init", "-q", "--bare", "origin.git"]
    git dir ["init", "-q", "-b", "root", "repo"]
    g ["config", "user.name", "t"]
    g ["config", "user.email", "t@t"]
    forM_ ["linux/build.sh", "linux/common.sh", "linux/run.sh", "linux/setup.sh", "linux/tests/proton-selection.sh", "linux/tests/reexec-in-nix.sh"] $ \f -> do
        write f ("#!/bin/sh\necho " <> f <> "\n")
        perms <- getPermissions (repo </> f)
        setPermissions (repo </> f) (setOwnerExecutable True perms)
    write "linux/config.example.env" "LARP_HOME=\n"
    write "LICENSE" "GPL\nv3\n"
    write "docs/controls.example.ini" "[keys]\na=b\n"
    write "docs/linux.md" "# Linux\n"
    write "crates/larp-shader/s.rs" "s\n"
    write "crates/larp-gpu/src/pipeline/p.rs" "p\n"
    write "shaders/replace/0123456789abcdef.compute.views" "v1\n"
    commit "root"
    g ["switch", "-q", "-c", "release/linux-v1.2.6-rc.1"]
    write "rel" "rel\n" >> commit "release"
    g ["tag", "-a", "-m", "the release", "v1.2.6-linux-rc.1"]
    g ["switch", "-q", "-c", "main", "root"]
    write "crates/larp-shader/s.rs" "m\n" >> commit "main: shader change"
    g ["switch", "-q", "-c", "pr600", "root"]
    write "pr600" "LARP_FIX600 switch\n" >> commit "pr 600"
    g ["switch", "-q", "-c", "pr700", "root"]
    write "pr700" "LARP_TRY700 switch\n" >> commit "pr 700"
    g ["switch", "-q", "-c", "user01/feat", "pr700"]
    write "feat" "feat\n" >> commit "Feat: fix for #12 and owner/x#5, thanks @someone"
    g ["switch", "-q", "-c", "user01/lone", "root"]
    write "lone" "lone\n"
    forM_ shaderChange $ \p -> write p "v2\n"
    commit "lone change"
    g ["switch", "-q", "-c", "user01/other", "root"]
    write "other" "other\n" >> commit "other change"
    g ["remote", "add", "upstream", dir </> "larpcity/larp.git"]
    g ["remote", "add", "origin", dir </> "origin.git"]
    g ["remote", "add", "fork", dir </> "user01/larp.git"]
    g ["push", "-q", "upstream", "release/linux-v1.2.6-rc.1", "main", "v1.2.6-linux-rc.1"]
    g ["push", "-q", "origin", "user01/other"]
    g ["fetch", "-q", "upstream"]
    g ["fetch", "-q", "origin"]
    g ["update-ref", "refs/remotes/upstream-pr/600", "pr600"]
    g ["update-ref", "refs/remotes/upstream-pr/700", "pr700"]
    g ["update-ref", "refs/remotes/upstream-pr/800", "main"]
    tagCommit <- shaOf repo "v1.2.6-linux-rc.1^{commit}"
    pr600 <- shaOf repo "pr600"
    pr700 <- shaOf repo "pr700"
    other <- shaOf repo "user01/other"
    -- The played install.
    let play = dir </> "Larp-play"
        file path bytes = createDirectoryIfMissing True (takeDirectory path) >> BS.writeFile path bytes
    file (play </> "bin/larp.exe") "played-exe\n"
    file (play </> "bin/larp.pdb") "pdb\n"
    file (play </> "bin/dlss/nvngx.dll") "dll\n"
    file (play </> "bin/msvcp140.dll") "dll\n"
    file (play </> "bin/shader-replace/a.dxil") "a\n"
    file (play </> "bin/shader-replace/heap-2097152/b.views") "b\n"
    file (play </> "bin/shader-replace/c.interface") "c1\nc2\n"
    -- The base release's UPDATE zip.
    let z = dir </> "basezip"
    forM_ ["README.txt", "README-LINUX.txt", "configure.cmd", "series-x.cmd", "series-s.cmd", "bin/configure.ps1", "bin/launch.ps1"] $ \f ->
        file (z </> "Larp" </> f) ("official " <> TE.encodeUtf8 (T.pack f) <> "\n")
    file (z </> "Larp/bin/larp.exe") "official-exe\n"
    file (z </> "Larp/bin/shader-replace/a.dxil") "official-a\n"
    file (z </> "Larp/bin/shader-replace/d.dxil") "official-only\n"
    file (z </> "Larp/bin/shader-replace/heap-2097152/b.views") "official b\r\n"
    file (z </> "Larp/BUILD.txt") ("LarpCity v1.2.6-linux-rc.1\r\nCommit: " <> TE.encodeUtf8 (renderSha tagCommit) <> "\r\n")
    file (z </> "INSTALL-UPDATE.txt") "official install\n"
    runProcess_ $ setWorkingDir z $ proc "zip" ["-q", "-r", dir </> "base.zip", "Larp", "INSTALL-UPDATE.txt"]
    baseZip <- BS.readFile (dir </> "base.zip")
    let list = dir </> "list"
        switches = dir </> "switches"
        template = dir </> "INSTALL.md"
    writeFile switches "# the help-test switches\nundo 600 LARP_FIX600=0 | shadow detail\ntry 700 LARP_TRY700=1 | turns on the new shadow filter | blocky shadow edges\nundo 999 LARP_NOT_CARRIED=0 | the sky\n"
    writeFile template (T.unpack sampleTemplate)
    let fx = Fx {dir, repo, play, list, switches, template, out = dir </> "out", baseZip, tagCommit, pr600, pr700, other}
    rebuildPlay fx ["upstream/main", "upstream-pr/600", "user01/feat", "user01/lone", "origin/user01/other"]
    body fx


-- | Play rebuilt from the base with these merges, the list and the
-- played install's BUILD.txt to match.
rebuildPlay :: Fx -> [String] -> IO ()
rebuildPlay fx refs = do
    let g = git fx.repo
    exists <- gitOut fx.repo ["branch", "--list", "user01/play"]
    if T.null exists
        then g ["switch", "-q", "-c", "user01/play", "upstream/release/linux-v1.2.6-rc.1"]
        else g ["switch", "-q", "user01/play"] >> g ["reset", "-q", "--hard", "upstream/release/linux-v1.2.6-rc.1"]
    forM_ refs $ \r -> g ["merge", "-q", "--no-ff", "--no-edit", "-m", "Merge " <> r <> " Into user01/play", r]
    writeFile fx.list $ unlines $ "# list" : "base: upstream/release/linux-v1.2.6-rc.1" : refs
    play <- shaOf fx.repo "user01/play"
    installBuild fx play "clean"


-- | The played install's BUILD.txt, as install-play.sh writes it.
installBuild :: Fx -> Sha -> Text -> IO ()
installBuild fx = installBuildOf fx "user01/play"


-- | 'installBuild' of a branch.
installBuildOf :: Fx -> Text -> Sha -> Text -> IO ()
installBuildOf fx branch commit state = do
    exe <- BS.readFile (fx.play </> "bin/larp.exe")
    writeFile (fx.play </> "BUILD.txt") $
        T.unpack $
            T.unlines
                [ "larp " <> branch <> " " <> renderSha commit <> " " <> state <> " - built 2026-12-08 01:54:28 EST"
                , "bin/larp.exe SHA-256 " <> T.toLower (renderSha256Upper $ sha256Strict exe)
                , "Overlaid on: larp v1.1.6"
                ]


-- | The fake forge: upstream's tag, release (its UPDATE zip and checksum
-- file served), and pull requests (one from our branch user01/other, a
-- decoy from another user's branch named user01/lone).
initialWorld :: Fx -> World
initialWorld fx = worldServing fx fx.baseZip


-- | 'initialWorld' with upstream's release serving another UPDATE zip
-- (its checksum file naming it).
worldServing :: Fx -> ByteString -> World
worldServing fx zipBytes =
    emptyWorld
        { tags = Map.fromList [((upstreamRepo, Tag "v1.2.6-linux-rc.1"), fx.tagCommit)]
        , releases = Map.fromList [(upstreamRepo, [release])]
        , downloads = Map.fromList [(url zipAsset, zipBytes), (url "SHA256SUMS.txt", sums)]
        , pulls =
            Map.fromList
                [
                    ( upstreamRepo
                    ,
                        [ pull 600 "Fix #77 for owner/x#5 (thanks @bob)" "alice" "fix-600" fx.pr600
                        , pull 700 "Shadow fix" "carol" "shadow" fx.pr700
                        , pull 3431 "Two samplers" "user01" "user01/other" fx.other
                        , pull 999 "Decoy" "mallory" "user01/lone" fx.other
                        ]
                    )
                ]
        , user = Right (Login "user01")
        }
  where
    zipAsset = "larp-v1.2.6-linux-rc.1-linux-UPDATE.zip"
    sums = TE.encodeUtf8 $ renderSha256Upper (sha256Strict zipBytes) <> "  " <> zipAsset <> "\n"
    url name = "https://forge.test/larpcity/larp/releases/download/v1.2.6-linux-rc.1/" <> name
    release =
        Release
            { releaseId = ReleaseId 86
            , tag = Tag "v1.2.6-linux-rc.1"
            , target = "release/linux-v1.2.6-rc.1"
            , title = "v1.2.6-linux-rc.1"
            , body = ""
            , author = Login "maintainer"
            , publication = Published
            , channel = PreRelease
            , assets = [Asset {assetId = AssetId i, name = AssetName n, size = 1, download = url n} | (i, n) <- [(1, zipAsset), (2, "SHA256SUMS.txt")]]
            }
    pull :: Integer -> Text -> Text -> Text -> Sha -> PullRequest
    pull n title author branch headSha =
        PullRequest
            { number = ForgeNumber (fromInteger n)
            , title
            , body = ""
            , author = Login author
            , state = Open
            , draft = False
            , head = FromBranch BranchHead {repo = upstreamRepo, branch = BranchName branch, sha = headSha}
            , headLabel = author <> ":" <> branch
            , baseRef = BranchName "main"
            , locked = False
            , mergeable = MergesCleanly
            , requestedReviewers = []
            , labels = []
            , url = ""
            }


upstreamRepo, forkRepo :: RepoRef
upstreamRepo = either (error . T.unpack) id $ parseRepoRef "larpcity/larp"
forkRepo = either (error . T.unpack) id $ parseRepoRef "user01/larp"


zipName :: Text
zipName = "larp-unofficial-v1.2.6-linux-rc.1.20261208T035900Z-UPDATE.zip"


-- | Every path the old fixture's zip carried.
required :: [FilePath]
required =
    [ "Larp/bin/configure.ps1"
    , "Larp/bin/larp.exe"
    , "Larp/bin/launch.ps1"
    , "Larp/controls.example.ini"
    , "Larp/configure.cmd"
    , "Larp/series-x.cmd"
    , "Larp/series-s.cmd"
    , "Larp/README-LINUX.txt"
    , "Larp/README.txt"
    , "Larp/linux/build.sh"
    , "Larp/linux/common.sh"
    , "Larp/linux/config.example.env"
    , "Larp/linux/run.sh"
    , "Larp/linux/setup.sh"
    , "Larp/linux/tests/proton-selection.sh"
    , "Larp/linux/tests/reexec-in-nix.sh"
    , "Larp/docs/linux.md"
    , "Larp/LICENSE.txt"
    , "INSTALL-UPDATE.txt"
    , "Larp/BUILD.txt"
    , "Larp/bin/shader-replace/a.dxil"
    , "Larp/bin/shader-replace/heap-2097152/b.views"
    ]


-- | A dry run at the fixture's time, played.
dryFlags :: PublishFlags
dryFlags = PublishFlags {unplayed = False, update = False, lead = Nothing, time = either (error . T.unpack) Just $ mkStamp "20261208T035900Z", dryRun = True, tester = Nothing}


------------------------------------------------------------------------
-- Running

-- | One step on the world; what it printed, how it ended, the world
-- after, the forge calls.
run :: Fx -> World -> PublishFlags -> Step -> IO ([Styled], Maybe PublishError, World, [FakeCall])
run = runShifted noShift


-- | 'run' on a host that numbers imports so.
runShifted :: NumberShift -> Fx -> World -> PublishFlags -> Step -> IO ([Styled], Maybe PublishError, World, [FakeCall])
runShifted numberShift fx world flags' step = do
    spec <- loadSpec "spec/releases.toml" >>= either (fail . T.unpack) pure
    base <- either (fail . T.unpack) pure $ mkBaseUrl "https://forge.test"
    let settings =
            PublishSettings
                { site = Site {forge = world.forge, web = "file://" <> T.pack fx.dir, upstream = upstreamRepo, fork = forkRepo, shift = numberShift}
                , baseUrl = base
                , hostId = HostId "test"
                , agent = either (error . T.unpack) id $ mkUserAgent "larp-tools/0.1.0"
                , gitUser = Login "user01"
                , forkRemote = "fork"
                , pushAuth = Nothing
                , repo = fx.repo
                , out = fx.out
                , listFile = fx.list
                , templateFile = fx.template
                , switchesFile = fx.switches
                , playDir = Just fx.play
                , playBranch = BranchName "user01/play"
                , owner = "user01"
                , terms = []
                , baseZip = Nothing
                , toolVersion = "test"
                , spec
                }
        input = PublishInput {step, flags = flags', settings, now = UTCTime (fromGregorian 2026 12 10) 0}
    ((printed, failure), world', calls) <-
        runEff
            . runFake world
            . runDownloadsDisk
            . runReleasesFake
            . runRefsFake
            . runPullsFake
            . runReleaseWritesDisk
            . runPackagesFake
            . runPackageWritesDisk
            . runRefWritesFake
            . runArchiveProcess
            . runFilesIO
            . runRepoWritesSynced fx.repo
            . runRepoProcess fx.repo []
            . runGitProcess []
            $ runPublish input
    assertPlainAscii $ said printed <> foldMap (describePublishError settings) failure
    pure (printed, failure, world', calls)


-- | What the steps printed, as text.
said :: [Styled] -> Text
said = plainText . styledLines


-- | A refusal whose message holds the text.
expectRefused :: Text -> Maybe PublishError -> Assertion
expectRefused why = \case
    Just (Refused msg) -> assertContains why msg
    got -> assertFailure $ "expected a refusal naming " <> show why <> ", got " <> show got


-- | Steps in order on a world, stopping at the first failure.
runSteps :: Fx -> World -> PublishFlags -> [Step] -> IO ([Styled], Maybe PublishError, World, [FakeCall])
runSteps = runShiftedSteps noShift


-- | 'runSteps' on a host that numbers imports so.
runShiftedSteps :: NumberShift -> Fx -> World -> PublishFlags -> [Step] -> IO ([Styled], Maybe PublishError, World, [FakeCall])
runShiftedSteps numberShift fx world flags' = \case
    [] -> pure ([], Nothing, world, [])
    s : rest -> do
        (printed, e, world', calls) <- runShifted numberShift fx world flags' s
        case e of
            Just _ -> pure (printed, e, world', calls)
            Nothing -> do
                (more, e', world'', calls') <- runShiftedSteps numberShift fx world' flags' rest
                pure (printed <> more, e', world'', calls <> calls')


-- | The real repository writes; a push also moves the fake forge's
-- branch, as the forge sees a push.
runRepoWritesSynced :: (IOE :> es, State World :> es) => FilePath -> Eff (RepoWrites : es) a -> Eff es a
runRepoWritesSynced repo = interpret_ $ \case
    WriteInputsCommit c -> runRepoWritesProcess PushesSent repo [] $ writeInputsCommit c
    FetchBranch remote branch -> runRepoWritesProcess PushesSent repo [] $ fetchBranch remote branch
    PushBranch p -> do
        result <- runRepoWritesProcess PushesSent repo [] $ pushBranch p
        when (result == Right ()) $ modify $ \w -> w {branches = Map.insert (forkRepo, p.branch) p.commit w.branches}
        pure result


-- | The fake forge's release writes; an upload reads the zip from disk.
runReleaseWritesDisk :: (IOE :> es, FakeForge es) => Eff (ReleaseWrites : es) a -> Eff es a
runReleaseWritesDisk = interpret_ $ \case
    CreateRelease repo new -> runReleaseWritesFake $ createRelease repo new
    UploadAsset repo rid name file -> do
        bytes <- liftIO $ BS.readFile file
        modify $ \w -> w {files = Map.insert file bytes w.files}
        runReleaseWritesFake $ uploadAsset repo rid name file
    DeleteAsset repo rid aid -> runReleaseWritesFake $ deleteAsset repo rid aid
    EditRelease repo rid edit -> runReleaseWritesFake $ editRelease repo rid edit
    DeleteRelease repo rid -> runReleaseWritesFake $ deleteRelease repo rid


-- | The fake registry's writes; an upload reads the file from disk.
runPackageWritesDisk :: (IOE :> es, FakeForge es) => Eff (PackageWrites : es) a -> Eff es a
runPackageWritesDisk = interpret_ $ \case
    PutPackageFile owner name version file path -> do
        bytes <- liftIO $ BS.readFile path
        modify $ \w -> w {files = Map.insert path bytes w.files}
        runPackageWritesFake $ putPackageFile owner name version file path
    DeletePackageVersion owner name version -> runPackageWritesFake $ deletePackageVersion owner name version


-- | The fake forge's downloads; a download to a file writes the disk.
runDownloadsDisk :: (IOE :> es, FakeForge es) => Eff (Downloads : es) a -> Eff es a
runDownloadsDisk = interpret_ $ \case
    DownloadToFile url path -> do
        world :: World <- get
        case Map.lookup (renderDownloadUrl url) world.downloads of
            Nothing -> pure $ Left $ DownloadStatus (renderDownloadUrl url) 404
            Just bytes -> liftIO (BS.writeFile path bytes) >> pure (Right ())
    FetchBytes url limit -> runDownloadsFake $ fetchBytes url limit
    HashDownload url -> runDownloadsFake $ hashDownload url


------------------------------------------------------------------------
-- git

git :: FilePath -> [String] -> IO ()
git dir args = do
    env <- gitEnv
    runProcess_ $ setEnv env $ setWorkingDir dir $ proc "git" args


gitOut :: FilePath -> [String] -> IO Text
gitOut dir args = do
    env <- gitEnv
    TE.decodeUtf8 . LBS.toStrict <$> readProcessStdout_ (setEnv env $ setWorkingDir dir $ proc "git" args)


gitText :: FilePath -> FilePath -> [String] -> IO Text
gitText dir program args = TE.decodeUtf8 . LBS.toStrict <$> readProcessStdout_ (setWorkingDir dir $ proc program args)


-- | This process's environment, with no user or system git config and a
-- fixed identity.
gitEnv :: IO [(String, String)]
gitEnv = do
    env <- getEnvironment
    let fixed =
            [ ("GIT_CONFIG_NOSYSTEM", "1")
            , ("GIT_CONFIG_GLOBAL", "/dev/null")
            , ("GIT_AUTHOR_NAME", "t")
            , ("GIT_AUTHOR_EMAIL", "t@t")
            , ("GIT_COMMITTER_NAME", "t")
            , ("GIT_COMMITTER_EMAIL", "t@t")
            ]
    pure $ fixed <> filter ((`notElem` map fst fixed) . fst) env


shaOf :: FilePath -> Text -> IO Sha
shaOf dir ref = shaFrom . T.strip <$> gitOut dir ["rev-parse", T.unpack ref]


shaFrom :: Text -> Sha
shaFrom = either (error . T.unpack) id . mkSha


-- | The inputs commit the last inputs step recorded.
tipOf :: Fx -> IO Sha
tipOf fx = do
    state <- T.lines <$> TIO.readFile (fx.out </> "publish.env")
    case [c | l <- state, Just c <- [T.stripPrefix "COMMIT=" l], not (T.null c)] of
        c : _ -> pure $ shaFrom c
        [] -> assertFailure "no COMMIT in publish.env"
