{- | The publish steps' pure decisions: the state file, the flags' rules
against it, the played install's BUILD.txt, the zip's plan and listing,
CRLF, the public-text checks, and the push's credentials.
-}
module LarpTools.PublishTest
    ( tests
    ) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Data.ByteString.Base64 qualified as Base64
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Build (fullSha)
import LarpTools.Config.Token (gitAuth, gitAuthEnvironment, tokenFromBytes)
import LarpTools.Forge.Release (ReleaseId (..))
import LarpTools.Forge.Types (BranchName (..), Tag (..), renderSha)
import LarpTools.Publish (InstallBuild (..), PublishFlags (..), flagRules, judgeInstall, parseInstallBuild, pushCommandLine, zipBuildCommit)
import LarpTools.Publish.Package (Entry (..), PackageFacts (..), Source (..), checkListing, planPackage, toCrlf)
import LarpTools.Publish.PlayList (mkStamp)
import LarpTools.Publish.PublicText (firstPersonWords, ownWordProblems, termProblems)
import LarpTools.Publish.State (Inputs (..), Packaged (..), Play (..), Shaders (..), State (..), UpdateOf (..), parseState, renderState)
import LarpTools.Publish.Step (Step (..))
import LarpTools.Release.Sha256 (renderSha256, sha256Strict)
import LarpTools.Repo (TreeFile (..))
import LarpTools.Review.Privacy (mkTerm)


tests :: TestTree
tests =
    testGroup
        "Publish"
        [ testCase "publish.env round-trips at every stage, and a shell reads its quoting" $ do
            stamp <- assertRight $ mkStamp "20261208T035900Z"
            let state play shaders update inputs = State {stamp, release = Tag "v1.3.0", played = fullSha "91a", baseCommit = fullSha "ba5e", play, shaders, update, tester = Nothing, inputs}
                checked = state (PlayedExe (sha256Strict "exe")) Official Nothing Nothing
                updateOf = Just UpdateOf {oldTip = fullSha "01d", tagCommit = fullSha "7a9", releaseId = ReleaseId 7}
                updating = state NotPlayed Built updateOf Nothing
                released = state NotPlayed Built updateOf $ Just Inputs {commit = fullSha "c0", packaged = Just Packaged {exeSha = sha256Strict "exe", officialZip = "o.zip", released = Just (ReleaseId 7)}}
                inputsOnly = state NotPlayed Built updateOf $ Just Inputs {commit = fullSha "c0", packaged = Nothing}
            mapM_ (\s -> assertRight (parseState (renderState s)) >>= (@?= s)) [checked, updating, released, inputsOnly]
            assertContains "TITLE='Update for v1.3.0 Linux (unofficial build, 2026-12-08)'\n" (renderState checked)
            assertContains "TAG=unofficial-v1.3.0-linux.20261208T035900Z\n" (renderState checked)
            assertLeft (parseState $ T.replace "SHADERS=official" "SHADERS=mine" $ renderState checked) >>= assertContains "SHADERS is 'mine'"
        , testCase "flags against the state: --update and --unplayed only for such a snapshot; push and release must repeat them" $ do
            stamp <- assertRight $ mkStamp "20261208T035900Z"
            let state play update = State {stamp, release = Tag "v1", played = fullSha "1", baseCommit = fullSha "2", play, shaders = Official, update, tester = Nothing, inputs = Nothing}
                played = state (PlayedExe (sha256Strict "e")) Nothing
                unplayed = state NotPlayed Nothing
                updating = state (PlayedExe (sha256Strict "e")) (Just UpdateOf {oldTip = fullSha "3", tagCommit = fullSha "4", releaseId = ReleaseId 7})
                flags u p = PublishFlags {unplayed = u, update = p, lead = Nothing, time = Nothing, dryRun = False, tester = Nothing}
                f = flags False False
            assertLeft (flagRules PackageStep (flags False True) played) >>= assertContains "check step ran without it: this snapshot makes a new release"
            assertLeft (flagRules PushStep f updating) >>= assertContains "say --update to push it as such"
            assertLeft (flagRules ReleaseStep (flags True False) played) >>= assertContains "ran without it: this snapshot is of the played install"
            assertLeft (flagRules ReleaseStep f unplayed) >>= assertContains "say --unplayed to release it as such"
            -- Positive controls.
            assertRight (flagRules PackageStep f unplayed)
            assertRight (flagRules ReleaseStep (flags True False) unplayed)
            assertRight (flagRules PushStep (flags False True) updating)
        , testCase "the played install's BUILD.txt: clean, the exe recorded, play's tree" $ do
            let sha = renderSha (fullSha "b1")
                exe = sha256Strict "played-exe"
                text state = T.unlines ["larp user01/play " <> sha <> " " <> state <> " - built 2026-12-08 01:54:28 EST", "bin/larp.exe SHA-256 " <> renderSha256 exe]
            good <- assertRight $ parseInstallBuild (text "clean")
            assertRight (judgeInstall (BranchName "user01/play") (fullSha "b1") good exe True)
            dirty <- assertRight $ parseInstallBuild (text "dirty:abc")
            assertLeft (judgeInstall (BranchName "user01/play") (fullSha "b1") dirty exe True) >>= assertContains "dirty:abc (built with uncommitted changes)"
            assertLeft (judgeInstall (BranchName "user01/play") (fullSha "b1") good (sha256Strict "other") True) >>= assertContains "SHA-256 is"
            assertLeft (judgeInstall (BranchName "user01/play") (fullSha "b1") good exe False) >>= assertContains "play changed since it was installed"
            noExe <- assertRight $ parseInstallBuild (T.unlines $ take 1 $ T.lines $ text "clean")
            assertLeft (judgeInstall (BranchName "user01/play") (fullSha "b1") noExe exe True) >>= assertContains "no 'bin/larp.exe SHA-256' line"
            assertLeft (parseInstallBuild "larp built\n") >>= assertContains "first line is not"
            good.builtFrom @?= fullSha "b1"
        , testCase "an upstream BUILD.txt's commit, CRLF or not" $ do
            zipBuildCommit ("LarpCity v1\r\nCommit: " <> renderSha (fullSha "c") <> "\r\n") @?= Just (fullSha "c")
            zipBuildCommit "LarpCity v1\n" @?= Nothing
        , testCase "the zip's plan: official shaders from the base zip; built ones from the install, text in CRLF" $ do
            let factsWith packaging files shaders =
                    PackageFacts
                        { packaging
                        , baseDir = "/b"
                        , baseFiles = files
                        , playDir = "/p"
                        , builtShaders = ["a.dxil", "heap/b.views", "c.interface"]
                        , shaders
                        , commit = fullSha "c"
                        , linuxFiles = [TreeFile "linux/run.sh" True, TreeFile "docs/linux.md" False]
                        , buildFile = "B"
                        , installFile = "I"
                        }
                packagingFiles = ["README.txt", "bin/launch.ps1"]
                baseFiles' = ["Larp/README.txt", "Larp/bin/launch.ps1", "Larp/bin/shader-replace/a.dxil", "Larp/BUILD.txt"]
                facts = factsWith packagingFiles baseFiles' Official
            official <- assertRight $ planPackage facts
            [(e.dest, e.source, e.crlf) | e <- official, "Larp/bin/shader-replace/" `T.isPrefixOf` e.dest]
                @?= [("Larp/bin/shader-replace/a.dxil", FromDisk "/b/Larp/bin/shader-replace/a.dxil", False)]
            [e.executable | e <- official, e.dest == "Larp/linux/run.sh"] @?= [True]
            [e.crlf | e <- official, e.dest `elem` ["Larp/LICENSE.txt", "Larp/controls.example.ini"]] @?= [True, True]
            built <- assertRight $ planPackage (factsWith packagingFiles baseFiles' Built)
            [(e.dest, e.crlf) | e <- built, "Larp/bin/shader-replace/" `T.isPrefixOf` e.dest]
                @?= [("Larp/bin/shader-replace/a.dxil", False), ("Larp/bin/shader-replace/heap/b.views", True), ("Larp/bin/shader-replace/c.interface", True)]
            assertLeft (planPackage (factsWith packagingFiles ["Larp/README.txt", "Larp/bin/launch.ps1"] Official)) >>= assertContains "no official compiled shaders to keep"
            assertLeft (planPackage (factsWith ["configure.cmd"] baseFiles' Official)) >>= assertContains "the base zip has no Larp/configure.cmd"
        , testCase "the zip's listing: Larp/ and INSTALL-UPDATE.txt only, no DLL, PDB or third-party folder" $ do
            assertRight (checkListing ["Larp/", "Larp/bin/larp.exe", "INSTALL-UPDATE.txt"])
            assertLeft (checkListing ["Larp/bin/larp.exe", "INSTALL-UPDATE.txt", "extra.txt"]) >>= assertContains "zip top level"
            assertLeft (checkListing ["Larp/bin/larp.pdb", "INSTALL-UPDATE.txt"]) >>= assertContains "larp.pdb"
            assertLeft (checkListing ["Larp/bin/dlss/x", "INSTALL-UPDATE.txt"]) >>= assertContains "Larp/bin/dlss/x"
        , testCase "CRLF as sed did it: one CR per line end, a last line without a newline keeps none" $ do
            toCrlf "a\nb\r\r\nc" @?= "a\r\nb\r\nc\r"
            toCrlf "c1\nc2\n" @?= "c1\r\nc2\r\n"
            toCrlf "" @?= ""
        , testCase "first person: we, our, us in any case and I; not in code, links or URLs, not a unit, not I/O" $ do
            firstPersonWords "Help US. With our fix We said I think so.\nTook 12 us, 3us; I/O; status; `our code`; [link](https://x/we/our) https://y/us"
                @?= ["US", "our", "We", "I"]
        , testCase "our words: no game, no first person, no login; terms and machine paths anywhere, the host's URLs aside" $ do
            ownWordProblems ["user01"] "the lead" "The game freezes" @?= ["the lead says \"game\""]
            ownWordProblems ["user01"] "the lead" "Fixes a hang, see https://forge.example/user01/larp" @?= []
            ownWordProblems ["user01"] "a subject" "user01's fix" @?= ["a subject names user01"]
            ownWordProblems ["user01"] "the lead" "Games and gamers" @?= []
            term <- assertRight $ mkTerm "Hush"
            termProblems "https://forge.example" [term] "notes.md" "a\nsee hush here\n" @?= ["notes.md line 2 holds \"Hush\""]
            termProblems "https://forge.example" [term] "notes.md" "https://forge.example/xyz/larp is fine\n" @?= []
            termProblems "https://forge.example" [] "BUILD.txt" "built in /home/p/larp\n" @?= ["BUILD.txt holds a machine path (/home/)"]
        , testCase "the push's credentials: the user and token as a Basic header for the forge's URLs only, in the environment" $ do
            let env = gitAuthEnvironment $ gitAuth "https://forge.example" "Lysergia" (tokenFromBytes "secret-789")
            lookup "GIT_CONFIG_KEY_0" env @?= Just "http.https://forge.example/.extraHeader"
            lookup "GIT_CONFIG_VALUE_0" env @?= Just ("Authorization: Basic " <> T.unpack (TE.decodeLatin1 $ Base64.encode "Lysergia:secret-789"))
            pushCommandLine "/r" "fork" (fullSha "c") (BranchName "play-1") @?= "git -C /r push fork " <> renderSha (fullSha "c") <> ":refs/heads/play-1"
        ]
