-- | @publish check@.
module LarpTools.Publish.Steps.Check
    ( stepCheck
    ) where

import Control.Monad (unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.Bifunctor (first)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import System.FilePath (takeFileName, (</>))

import Data.Text qualified as T

import LarpTools.Files (listFiles, makeDirectory, readBytes, removeFile, removeTree)
import LarpTools.Forge.Effect.Refs (getBranchCommit, getTagCommit)
import LarpTools.Forge.Effect.Releases (getReleaseByTag)
import LarpTools.Forge.Release (Release (..))
import LarpTools.Forge.Types (BranchName (..), Sha, Tag (..), renderRepoRef, renderSha)
import LarpTools.Publish.Changes (describeChangesError, gatherMerges)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.Internal (Run, Steps, absent, fileOp, git, gitWrite, refuseLeft, resolved, showId, utf8, writeState)
import LarpTools.Publish.Internal.Base (checkPlayed, fetchBaseZip, zipBuildCommitOf)
import LarpTools.Publish.Internal.Snapshot (snapshotAbsent)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.PlayList (Base (..), BaseRelease (..), Names (..), PlayList (..), baseRelease, parsePlayList, snapshotNames, stampAt)
import LarpTools.Publish.State (Play (..), Shaders (..), State (..), UpdateOf (..))
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Release.Spec (ReleaseSpec (..))
import LarpTools.Repo (changedPaths, fetchBranch, isAncestorOf, resolveCommit, treesMatchOutside)


-- | @check@: play, the played install, the base release, the list and
-- the fork, checked; the state for the later steps written.
stepCheck :: (Steps es) => PublishInput -> Run es [Text]
stepCheck input = do
    let s = input.settings
        branch = s.playBranch.unBranchName
    commit <- resolved ("no branch " <> branch <> " in " <> T.pack s.repo) =<< git "rev-parse" (resolveCommit branch)
    playedExe <-
        if input.flags.unplayed
            then pure Nothing
            else Just <$> checkPlayed s commit
    listText <- utf8 s.listFile =<< fileOp (readBytes s.listFile)
    list <- refuseLeft $ first (\why -> why <> " (" <> T.pack s.listFile <> ")") $ parsePlayList listText
    release <- refuseLeft $ baseRelease list.base
    (releaseTag, baseCommit) <- case release of
        TagRelease tag ref -> do
            tagCommit <-
                absent (getTagCommit s.site.upstream tag) >>= \case
                    Nothing -> throwE $ Refused $ "upstream has no release tag " <> tag.unTag <> " for the base " <> baseName list
                    Just c -> pure c
            base <- resolved ("no ref " <> ref <> " in " <> T.pack s.repo) =<< git "rev-parse" (resolveCommit ref)
            when (base /= tagCommit) $
                throwE $
                    Refused $
                        "the base " <> baseName list <> " (" <> renderSha base <> ") is not the release tag " <> tag.unTag <> " (" <> renderSha tagCommit <> ")"
            pure (tag, base)
        PinnedRelease tag ref pin -> do
            refCommit <- resolved ("no ref " <> ref <> " in " <> T.pack s.repo) =<< git "rev-parse" (resolveCommit ref)
            base <- resolved ("the base's pinned commit " <> pin <> " is not in " <> T.pack s.repo) =<< git "rev-parse" (resolveCommit pin)
            onBranch <- git "merge-base" $ isAncestorOf base refCommit
            unless onBranch $ throwE $ Refused $ "the base's pinned commit " <> pin <> " is not on " <> ref
            pure (tag, base)
    contains <- git "merge-base" $ isAncestorOf baseCommit commit
    unless contains $ throwE $ Refused $ branch <> " does not contain " <> releaseTag.unTag <> " (" <> renderSha baseCommit <> ")"
    shaderChanges <- git "diff" $ changedPaths baseCommit commit (toListNE s.spec.shaderInputs)
    let shaders = if null shaderChanges then Official else Built
    _ <- ExceptT $ first (\e -> Refused $ T.pack s.listFile <> " does not describe the played build: " <> describeChangesError e) <$> gatherMerges baseCommit commit list
    let stamp = fromMaybe (stampAt input.now) input.flags.time
        names = snapshotNames releaseTag stamp
    update <-
        if input.flags.update
            then Just <$> snapshotPresent s names commit
            else Nothing <$ snapshotAbsent s names
    clearOut s
    zipPath <- fetchBaseZip s releaseTag
    built <- zipBuildCommitOf zipPath
    when (built /= Just baseCommit) $
        throwE $
            Refused $
                T.pack (takeFileName zipPath)
                    <> " of upstream's release "
                    <> releaseTag.unTag
                    <> " is built from "
                    <> maybe "no commit" renderSha built
                    <> ", not the base's "
                    <> renderSha baseCommit
    let state =
            State
                { stamp
                , release = releaseTag
                , played = commit
                , baseCommit
                , play = maybe NotPlayed (PlayedExe . fst) playedExe
                , shaders
                , update
                , inputs = Nothing
                }
    writeState s state
    pure $
        [ "check: upstream release " <> releaseTag.unTag <> ", " <> T.pack (takeFileName zipPath) <> " built from " <> renderSha baseCommit
        , "check: OK: "
            <> renderSha commit
            <> " ("
            <> maybe "not played: --unplayed" (\(_, from) -> "tree of played " <> T.take 12 (renderSha from)) playedExe
            <> ") on "
            <> releaseTag.unTag
            <> "; snapshot "
            <> names.snapshot.unBranchName
            <> ", tag "
            <> names.tag.unTag
            <> "; "
            <> (case shaders of Official -> "official"; Built -> "built")
            <> " compiled shaders"
        ]
            <> [ "check: --update: release "
                    <> showId u.releaseId
                    <> "; tag at "
                    <> renderSha u.tagCommit
                    <> ", branch at "
                    <> renderSha u.oldTip
                    <> "; play unchanged"
               | Just u <- [update]
               ]
  where
    baseName list = case list.base of
        BaseRef ref -> ref
        BasePinned ref pin _ -> ref <> "@" <> pin
    toListNE (x :| xs) = x : xs


-- | --update: the branch, its tag and their release are on the fork; the
-- tag's commit is on the branch; play's tree is the same at both and at
-- play.
snapshotPresent :: (Steps es) => PublishSettings -> Names -> Sha -> Run es UpdateOf
snapshotPresent s names commit = do
    oldTip <- absent (getBranchCommit s.site.fork names.snapshot) >>= maybe (throwE $ Refused $ "--update: the snapshot branch " <> names.snapshot.unBranchName <> " is not on " <> renderRepoRef s.site.fork) pure
    tagCommit <- absent (getTagCommit s.site.fork names.tag) >>= maybe (throwE $ Refused $ "--update: the tag " <> names.tag.unTag <> " is not on " <> renderRepoRef s.site.fork) pure
    local <- git "rev-parse" $ resolveCommit (renderSha oldTip)
    when (isNothing local) $ gitWrite "fetch" $ fetchBranch s.forkRemote names.snapshot
    tagLocal <- git "rev-parse" $ resolveCommit (renderSha tagCommit)
    onBranch <- if isJust tagLocal then git "merge-base" (isAncestorOf tagCommit oldTip) else pure False
    unless onBranch $
        throwE $
            Refused $
                "--update: the tag " <> names.tag.unTag <> " (" <> renderSha tagCommit <> ") is not on the snapshot branch " <> names.snapshot.unBranchName <> " (" <> renderSha oldTip <> ")"
    sameAtTip <- git "diff" $ treesMatchOutside commit oldTip [s.spec.inputsDir]
    unless sameAtTip $
        throwE $
            Refused $
                "--update: play's tree (" <> renderSha commit <> ") is not the tree of " <> names.snapshot.unBranchName <> " (" <> renderSha oldTip <> ") outside " <> s.spec.inputsDir
    sameAtTag <- git "diff" $ treesMatchOutside commit tagCommit [s.spec.inputsDir]
    unless sameAtTag $
        throwE $
            Refused $
                "--update: play's tree (" <> renderSha commit <> ") is not the tree of the tag " <> names.tag.unTag <> " (" <> renderSha tagCommit <> ") outside " <> s.spec.inputsDir
    release <- absent (getReleaseByTag s.site.fork names.tag) >>= maybe (throwE $ Refused $ "--update: no release of the tag " <> names.tag.unTag <> " on " <> renderRepoRef s.site.fork) pure
    pure UpdateOf {oldTip, tagCommit, releaseId = release.releaseId}


-- | Remove what earlier runs left in the out folder.
clearOut :: (Steps es) => PublishSettings -> Run es ()
clearOut s = do
    fileOp $ makeDirectory s.out
    lift $ mapM_ (removeFile . (s.out </>)) ["publish.env", "facts.json", "notes.md"]
    lift $ mapM_ (removeTree . (s.out </>)) ["stage", "base", "base-x", "inputs"]
    found <- fileOp $ listFiles s.out
    lift $ mapM_ (removeFile . (s.out </>)) [f | f <- found, '/' `notElem` f, "larp-" `T.isPrefixOf` T.pack f, "-UPDATE.zip" `isSuffixOf` f]
