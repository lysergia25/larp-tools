{- | @publish package@: the UPDATE zip, staged from the base release's
zip, the played install and the inputs commit.
-}
module LarpTools.Publish.Steps.Package
    ( stepPackage
    ) where

import Control.Monad (forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (throwE)
import Data.Bifunctor (first)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import System.FilePath (takeFileName, (</>))

import Data.Text qualified as T

import LarpTools.Archive (listEntries, makeZip, unpack)
import LarpTools.Files (copyFileTo, fileSize, hashFile, listFiles, pathExists, readBytes, removeFile, removeTree, writeBytes)
import LarpTools.Forge.Types (Tag (..))
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.Internal (Run, Steps, archive, fileOp, git, loadState, readFacts, refuseAll, refuseLeft, utf8, writeState)
import LarpTools.Publish.Internal.Base (checkPlayed, fetchBaseZip, zipBuildCommitOf)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.Notes (Rendering (..), describeNotesError)
import LarpTools.Publish.Notes qualified as Notes
import LarpTools.Publish.Package (Entry (..), PackageFacts (..), Source (..), checkListing, planPackage, toCrlf)
import LarpTools.Publish.PlayList (Names (..))
import LarpTools.Publish.PublicText (termProblems)
import LarpTools.Publish.State (Inputs (..), Packaged (..), Play (..), Shaders (..), State (..), stateNames, stateTestBuild, stateTesting)
import LarpTools.Publish.Types (PublishInput (..), PublishSettings (..))
import LarpTools.Release.Spec (ReleaseSpec (..))
import LarpTools.Repo (CommitInfo (..), commitInfo, showFile, treeFiles)


-- | @package@: the snapshot's UPDATE zip.
stepPackage :: (Steps es) => PublishInput -> Run es [Text]
stepPackage input = do
    let s = input.settings
    state <- loadState input
    inputs <- maybe (throwE $ Refused "no inputs commit in publish.env; run the inputs step first") pure state.inputs
    factsExist <- lift $ pathExists (s.out </> "facts.json")
    unless factsExist $ throwE $ Refused "no facts.json in the out folder; run the inputs step first"
    dir <- maybe (throwE $ Refused "no played install: give --play DIR or [publish] played-install") pure s.playDir
    exe <- case state.play of
        PlayedExe sha -> pure sha
        NotPlayed -> fst <$> checkPlayed s state.played
    facts <- readFacts s
    base <- case s.baseZip of
        Just path -> pure path
        Nothing -> do
            fetched <- lift $ listFiles (s.out </> "base")
            case [f | Right fs <- [fetched], f <- fs, ".zip" `isSuffixOf` f, '/' `notElem` f] of
                [one] -> pure $ s.out </> "base" </> one
                _ -> fetchBaseZip s state.release
    builtFrom <- zipBuildCommitOf base
    when (builtFrom /= Just state.baseCommit) $
        throwE $
            Refused $
                T.pack base <> " is not the " <> state.release.unTag <> " UPDATE zip (its BUILD.txt names another commit)"
    let stage = s.out </> "stage"
        unpacked = s.out </> "base-x"
        names = stateNames state
        zipPath = s.out </> T.unpack names.zipName
        officialZip = T.pack $ takeFileName base
    lift $ removeTree stage
    lift $ removeTree unpacked
    archive $ unpack base unpacked
    baseFiles <- fileOp $ listFiles unpacked
    builtShaders <- case state.shaders of
        Built -> fileOp $ listFiles (dir </> "bin" </> "shader-replace")
        Official -> pure []
    linuxFiles <- git "ls-tree" $ treeFiles inputs.commit ["linux", "docs/linux.md"]
    template <- utf8 s.templateFile =<< fileOp (readBytes s.templateFile)
    let rendering =
            Rendering
                { site = s.site
                , facts
                , testing = stateTesting state
                , template
                , zipName = names.zipName
                , exeSha = exe
                , officialZip
                , tester = stateTestBuild state
                }
        build = Notes.buildTxt rendering
    install <- refuseLeft $ first describeNotesError $ Notes.installText rendering
    refuseAll $ termProblems s.site.web s.terms "BUILD.txt" build <> termProblems s.site.web s.terms "INSTALL-UPDATE.txt" install
    entries <-
        refuseLeft $
            planPackage
                PackageFacts
                    { packaging = toListNE s.spec.packaging
                    , baseDir = unpacked
                    , baseFiles
                    , playDir = dir
                    , builtShaders
                    , shaders = state.shaders
                    , commit = inputs.commit
                    , linuxFiles
                    , buildFile = build
                    , installFile = install
                    }
    forM_ entries $ stageEntry stage
    lift $ removeTree unpacked
    staged <- fileOp $ hashFile (stage </> "Larp" </> "bin" </> "larp.exe")
    when (staged /= exe) $ throwE $ Refused "larp.exe changed since the check step"
    info <- git "log" $ commitInfo inputs.commit
    lift $ removeFile zipPath
    archive $ makeZip stage ["Larp", "INSTALL-UPDATE.txt"] info.time zipPath
    lift $ removeTree stage
    listing <- archive $ listEntries zipPath
    refuseLeft $ checkListing listing
    size <- fileOp $ fileSize zipPath
    writeState s state {inputs = Just inputs {packaged = Just Packaged {exeSha = exe, officialZip, released = Nothing}}}
    pure
        [ "package: "
            <> T.pack zipPath
            <> " ("
            <> T.pack (show size)
            <> " bytes, "
            <> T.pack (show $ length $ filter (not . ("/" `T.isSuffixOf`)) listing)
            <> " files; "
            <> (case state.shaders of Official -> "official"; Built -> "built")
            <> " compiled shaders)"
        ]
  where
    toListNE (x :| xs) = x : xs


-- | Put one entry in the stage.
stageEntry :: (Steps es) => FilePath -> Entry -> Run es ()
stageEntry stage entry = case (entry.source, entry.crlf) of
    (FromDisk path, False) -> fileOp $ copyFileTo path target
    (FromDisk path, True) -> fileOp (readBytes path) >>= write
    (FromRepo commit path, _) -> git ("show " <> path) (showFile commit path) >>= write
    (Made bytes, _) -> write bytes
  where
    target = stage </> T.unpack entry.dest
    write bytes = fileOp $ writeBytes target (if entry.crlf then toCrlf bytes else bytes) entry.executable
