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
import LarpTools.Forge.Package (PackageVersion (..))
import LarpTools.Forge.Release (Release (..))
import LarpTools.Forge.Types (BranchName (..), Owner (..), RepoRef (..), Sha, Tag (..), renderRepoRef, renderSha)
import LarpTools.Publish.Changes (describeChangesError, gatherMerges)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.InstallBuild (InstallBuild (..))
import LarpTools.Publish.Internal (Run, Steps, absent, fileOp, git, gitWrite, refuseLeft, resolved, showId, utf8, writeState)
import LarpTools.Publish.Internal.Base (checkPlayed, checkTestBuild, fetchBaseZip, zipBuildCommitOf)
import LarpTools.Publish.Internal.Snapshot (snapshotAbsent, versionAbsent)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.PlayList (Base (..), BaseRelease (..), Names (..), PlayList (..), baseRelease, parsePlayList, snapshotNames, stampAt)
import LarpTools.Publish.State (Play (..), Shaders (..), State (..), TesterOf (..), UpdateOf (..))
import LarpTools.Publish.Tester (TesterName, renderTestVersion, testVersion)
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Release.Sha256 (Sha256)
import LarpTools.Release.Spec (ReleaseSpec (..))
import LarpTools.Repo (changedPaths, fetchBranch, isAncestorOf, mergeBase, resolveCommit, treesMatchOutside)


-- | @check@: play (or, for a test build, the installed build), the
-- played install, the base release, the list and the fork (or the
-- registry), checked; the state for the later steps written.
stepCheck :: (Steps es) => PublishInput -> Run es [Text]
stepCheck input = do
    let s = input.settings
    subject <- case input.flags.tester of
        Nothing -> playSubject input
        Just name -> testSubject s name
    let commit = subject.commit
        branch = subject.branch
        playedExe = subject.played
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
    _ <-
        ExceptT $
            first (\e -> Refused $ T.pack s.listFile <> " does not describe " <> subject.listWhat <> ": " <> describeChangesError e)
                <$> gatherMerges baseCommit subject.listCommit list
    let stamp = fromMaybe (stampAt input.now) input.flags.time
        names = snapshotNames releaseTag stamp
    update <- case subject.tester of
        Just t -> Nothing <$ versionAbsent s (testVersion t.name commit)
        Nothing
            | input.flags.update -> Just <$> snapshotPresent s names commit
            | otherwise -> Nothing <$ snapshotAbsent s names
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
                , tester = subject.tester
                , inputs = Nothing
                }
        shaderWord = case shaders of Official -> "official"; Built -> "built"
    writeState s state
    pure $
        ("check: upstream release " <> releaseTag.unTag <> ", " <> T.pack (takeFileName zipPath) <> " built from " <> renderSha baseCommit) : case subject.tester of
            Just t ->
                [ "check: OK: test build "
                    <> unPackageVersion (renderTestVersion $ testVersion t.name commit)
                    <> " of "
                    <> t.branch.unBranchName
                    <> " at "
                    <> renderSha commit
                    <> " (a clean build); on play at "
                    <> T.take 12 (renderSha subject.listCommit)
                    <> " and "
                    <> releaseTag.unTag
                    <> "; "
                    <> shaderWord
                    <> " compiled shaders; not in "
                    <> s.site.fork.owner.unOwner
                    <> "'s package registry yet"
                ]
            Nothing -> releaseLines releaseTag names commit playedExe shaderWord update
  where
    baseName list = case list.base of
        BaseRef ref -> ref
        BasePinned ref pin _ -> ref <> "@" <> pin
    toListNE (x :| xs) = x : xs


-- | What a release's check says it found.
releaseLines :: Tag -> Names -> Sha -> Maybe (a, Sha) -> Text -> Maybe UpdateOf -> [Text]
releaseLines releaseTag names commit playedExe shaderWord update =
    [ "check: OK: "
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
        <> shaderWord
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


-- | What is published: the commit built and its branch, the played
-- install's exe and commit (none for @--unplayed@), the commit the play
-- list describes, and the test build, if it is one.
data Subject = Subject
    { commit :: Sha
    , branch :: Text
    , played :: Maybe (Sha256, Sha)
    , listCommit :: Sha
    , listWhat :: Text
    -- ^ The list's commit, for a message.
    , tester :: Maybe TesterOf
    }


-- | A release's: play, and the played install unless @--unplayed@.
playSubject :: (Steps es) => PublishInput -> Run es Subject
playSubject input = do
    let s = input.settings
        branch = s.playBranch.unBranchName
    commit <- resolved ("no branch " <> branch <> " in " <> T.pack s.repo) =<< git "rev-parse" (resolveCommit branch)
    played <-
        if input.flags.unplayed
            then pure Nothing
            else Just <$> checkPlayed s commit
    pure Subject {commit, branch, played, listCommit = commit, listWhat = "the played build", tester = Nothing}


-- | A test build's: the installed build (a clean one, of any branch), and
-- the play it leaves (its merge base with play), which the list must
-- describe.
testSubject :: (Steps es) => PublishSettings -> TesterName -> Run es Subject
testSubject s name = do
    (build, exe) <- checkTestBuild s
    let commit = build.builtFrom
        playName = s.playBranch.unBranchName
    _ <- resolved ("no branch " <> playName <> " in " <> T.pack s.repo) =<< git "rev-parse" (resolveCommit playName)
    onPlay <- git "merge-base" $ mergeBase (renderSha commit) playName
    pure
        Subject
            { commit
            , branch = build.builtBranch.unBranchName
            , played = Just (exe, commit)
            , listCommit = onPlay
            , listWhat = playName <> " at " <> T.take 12 (renderSha onPlay) <> ", where " <> build.builtBranch.unBranchName <> " leaves it"
            , tester = Just TesterOf {name, branch = build.builtBranch}
            }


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
