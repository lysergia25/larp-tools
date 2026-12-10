{- | @larp-tools publish@: a play build as a release on the host's fork,
in steps, each reading what the earlier ones left in the out folder
(@publish.env@, "LarpTools.Publish.State"):

- @check@: play's commit; unless @--unplayed@, the played install is an
  install-play.sh build of play's tree, clean, its @larp.exe@ the one it
  recorded; the list's @base:@ line is an official Linux release whose
  tag (or pin) is the base's commit, and play contains it; the list is
  what play merged; the snapshot's names; the fork has neither the
  snapshot branch nor its tag (with @--update@: both, the tag on the
  branch, play's tree unchanged, and the release); upstream's release
  has one Linux UPDATE zip its checksums vouch for, built from the base
  (@Larp/BUILD.txt@'s @Commit:@). Whose compiled shaders the zip takes.
- @inputs@: the facts ("LarpTools.Publish.Changes"), and the inputs
  commit on play (or, updating, on the branch's tip): play's tree plus
  @.github/fork-release/@ with the record of how the release is made.
  No ref moves.
- @package@: the UPDATE zip ("LarpTools.Publish.Package").
- @notes@: the release body ("LarpTools.Publish.Notes").
- @push@: the snapshot branch to the fork's remote (the token as a
  header on the forge), read back.
- @release@: @release create@ (or @update@) of "LarpTools.Release.Publish".

@--dry-run@ runs every check and step, but push and release print what
they would do. Each step's decisions are pure functions over what it
gathered; the steps here gather, decide, then carry out.
-}
module LarpTools.Publish
    ( -- * Running
      PublishFlags (..)
    , PublishSettings (..)
    , PublishInput (..)
    , runPublish

      -- * Decisions
    , flagRules
    , InstallBuild (..)
    , BuildState (..)
    , parseInstallBuild
    , judgeInstall
    , zipBuildCommit
    , hostRecord
    , releaseEnv
    , pushCommandLine

      -- * Errors
    , PublishError (..)
    , ReleaseCommand (..)
    , describePublishError
    , publishExitCode
    ) where

import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.List (isSuffixOf)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Effectful (Eff, (:>))
import System.FilePath (takeFileName, (</>))

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Archive (Archive, ArchiveFailure, describeArchiveFailure, listEntries, makeZip, readEntry, unpack)
import LarpTools.Config.Token (GitAuth)
import LarpTools.Files (FileFailure, Files, copyFileTo, describeFileFailure, fileSize, hashFile, listFiles, makeDirectory, pathExists, readBytes, removeFile, removeTree, writeBytes)
import LarpTools.Forge.Effect.Downloads (Downloads)
import LarpTools.Forge.Effect.Pulls (Pulls)
import LarpTools.Forge.Effect.Refs (Refs, getBranchCommit, getTagCommit)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites)
import LarpTools.Forge.Effect.Releases (Releases, getReleaseByTag)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Release (Release (..), ReleaseId (..))
import LarpTools.Forge.Types (BaseUrl, BranchName (..), HostId (..), Login (..), Owner (..), RepoRef (..), Sha, Tag (..), UserAgent, mkSha, renderRepoRef, renderSha)
import LarpTools.Git (Git, GitFailure, describeGitFailure)
import LarpTools.Publish.Changes (ChangesInput (..), describeChangesError, gatherFacts, gatherMerges)
import LarpTools.Publish.Facts (Change (..), Extra (..), Facts (..), Switch (..), SwitchKind (..), decodeFacts, encodeFacts, retarget)
import LarpTools.Publish.Markup (Site (..), notifyProblems)
import LarpTools.Publish.Notes (Rendering (..), describeNotesError, notesBody)
import LarpTools.Publish.Notes qualified as Notes
import LarpTools.Publish.Numbers (shiftBy, shiftFrom)
import LarpTools.Publish.Package (Entry (..), PackageFacts (..), Source (..), checkListing, planPackage, toCrlf)
import LarpTools.Publish.PlayList (Base (..), BaseRelease (..), Names (..), PlayList (..), Stamp, baseRelease, parsePlayList, renderStamp, snapshotNames, stampAt, stampTime)
import LarpTools.Publish.PublicText (ownWordProblems, termProblems)
import LarpTools.Publish.State (Inputs (..), Packaged (..), Play (..), Shaders (..), State (..), UpdateOf (..), parseState, renderState, shellQuote, stateNames, stateTesting)
import LarpTools.Publish.Step (Step (..))
import LarpTools.Release.AssetKind (AssetKind (..))
import LarpTools.Release.Checksum (verifiedPath)
import LarpTools.Release.FetchBase (FetchInput (..), Fetched (..), describeFetchBaseError, fetchBase, fetchExitCode)
import LarpTools.Release.Publish (CreateInput (..), Outcome (..), ReleaseError, UpdateInput (..), Wanted (..), describeReleaseError, releaseCreate, releaseExitCode, releaseUpdate, renderReleaseOutcome)
import LarpTools.Release.Sha256 (Sha256, parseSha256, renderSha256)
import LarpTools.Release.Spec (ReleaseSpec (..))
import LarpTools.Repo
    ( CommitInfo (..)
    , InputFile (..)
    , InputsCommit (..)
    , Push (..)
    , Repo
    , RepoWrites
    , changedPaths
    , commitInfo
    , fetchBranch
    , isAncestorOf
    , pushBranch
    , remoteUrl
    , resolveCommit
    , resolveTree
    , showFile
    , treeFiles
    , treesMatchOutside
    , writeInputsCommit
    )
import LarpTools.Review.Privacy (Term)


-- | The command line's choices.
data PublishFlags = PublishFlags
    { unplayed :: Bool
    , update :: Bool
    , lead :: Maybe FilePath
    -- ^ inputs: markdown printed first in the notes (what this release
    -- is for), recorded as @lead.md@.
    , time :: Maybe Stamp
    -- ^ check: the snapshot's time instead of now.
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | The host, this machine's paths, and the release knowledge.
data PublishSettings = PublishSettings
    { site :: Site
    , baseUrl :: BaseUrl
    , hostId :: HostId
    , agent :: UserAgent
    , gitUser :: Login
    -- ^ Pushes to the fork and makes the release.
    , forkRemote :: Text
    , pushAuth :: Maybe GitAuth
    -- ^ For a push to the forge; absent without a token.
    , repo :: FilePath
    , out :: FilePath
    -- ^ Absolute.
    , listFile :: FilePath
    , templateFile :: FilePath
    , switchesFile :: FilePath
    , playDir :: Maybe FilePath
    , playBranch :: BranchName
    , owner :: Text
    , terms :: [Term]
    , baseZip :: Maybe FilePath
    -- ^ The base release's UPDATE zip for package, instead of the one
    -- check fetched.
    , toolVersion :: Text
    , spec :: ReleaseSpec
    }


-- | A run.
data PublishInput = PublishInput
    { step :: Step
    , flags :: PublishFlags
    , settings :: PublishSettings
    , now :: UTCTime
    }


-- | Why a step stopped.
data PublishError
    = -- | A check said no; nothing public was written.
      Refused Text
    | -- | A read, a tool or a local write failed; nothing public was
      -- written.
      Broken Text
    | -- | The push happened and the branch is not as planned.
      PushedWrong Text
    | -- | The release command failed (its own error says what is left).
      ReleaseFailed ReleaseCommand Tag ReleaseError
    | -- | After an update, the tag moved.
      TagMoved Text
    deriving stock (Eq, Show)


-- | Which @release@ command the release step ran.
data ReleaseCommand
    = CreateRelease
    | UpdateRelease
    deriving stock (Eq, Show)


-- | As the command line spells it.
releaseCommandWord :: ReleaseCommand -> Text
releaseCommandWord = \case
    CreateRelease -> "create"
    UpdateRelease -> "update"


-- | One message for a person.
describePublishError :: PublishSettings -> PublishError -> Text
describePublishError settings = \case
    Refused why -> why
    Broken why -> why
    PushedWrong why -> why
    ReleaseFailed command tag failure -> "release " <> releaseCommandWord command <> ": " <> describeReleaseError settings.site.fork tag failure
    TagMoved why -> why


-- | 1 refused or failed with nothing public written; 5 something public
-- was written and is not as planned (fix it by hand). (2, usage and
-- config, is Main's.)
publishExitCode :: PublishError -> Int
publishExitCode = \case
    Refused _ -> 1
    Broken _ -> 1
    PushedWrong _ -> 5
    ReleaseFailed _ _ failure -> if releaseExitCode failure == 5 then 5 else 1
    TagMoved _ -> 5


type Steps es =
    ( Repo :> es
    , RepoWrites :> es
    , Files :> es
    , Archive :> es
    , Pulls :> es
    , Refs :> es
    , Releases :> es
    , ReleaseWrites :> es
    , Downloads :> es
    , Git :> es
    )


type Run es a = ExceptT PublishError (Eff es) a


-- | Run a step (or all); the lines each step printed, and the error that
-- stopped them, if any.
runPublish :: (Steps es) => PublishInput -> Eff es ([Text], Maybe PublishError)
runPublish input = go steps
  where
    steps = case input.step of
        AllSteps -> [CheckStep, InputsStep, PackageStep, NotesStep, PushStep, ReleaseStep]
        one -> [one]
    go = \case
        [] -> pure ([], Nothing)
        s : rest ->
            runExceptT (runStep input {step = s}) >>= \case
                Left e -> pure ([], Just e)
                Right printed -> do
                    (more, e) <- go rest
                    pure (printed <> more, e)


runStep :: (Steps es) => PublishInput -> Run es [Text]
runStep input = case input.step of
    CheckStep -> stepCheck input
    InputsStep -> stepInputs input
    PackageStep -> stepPackage input
    NotesStep -> stepNotes input
    PushStep -> stepPush input
    ReleaseStep -> stepRelease input
    AllSteps -> pure []


------------------------------------------------------------------------
-- check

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


-- | The played install is play: an install-play.sh build of play's tree,
-- clean, its @larp.exe@ the one it recorded. Its @larp.exe@'s SHA-256,
-- and the commit it was built from.
checkPlayed :: (Steps es) => PublishSettings -> Sha -> Run es (Sha256, Sha)
checkPlayed s commit = do
    dir <- maybe (throwE $ Refused "no played install: give --play DIR or [publish] played-install") pure s.playDir
    let buildFile = dir </> "BUILD.txt"
    exists <- lift $ pathExists buildFile
    unless exists $ throwE $ Refused $ "no BUILD.txt in " <> T.pack dir <> ": not an install-play.sh install"
    text <- utf8 buildFile =<< fileOp (readBytes buildFile)
    build <- refuseLeft $ parseInstallBuild text
    now <- fileOp $ hashFile (dir </> "bin" </> "larp.exe")
    builtTree <-
        git "rev-parse" (resolveCommit (renderSha build.builtFrom)) >>= \case
            Nothing -> throwE $ Refused $ "the played commit " <> renderSha build.builtFrom <> " is not in " <> T.pack s.repo
            Just c -> git "rev-parse" $ resolveTree c
    playTree <- git "rev-parse" $ resolveTree commit
    refuseLeft $ judgeInstall s.playBranch commit build now (builtTree == playTree)
    pure (now, build.builtFrom)


-- | What an install-play.sh @BUILD.txt@ says: the commit built, and the
-- @larp.exe@ it installed.
data InstallBuild = InstallBuild
    { builtFrom :: Sha
    , buildState :: BuildState
    , recordedExe :: Maybe Sha256
    , firstLine :: Text
    }
    deriving stock (Eq, Show)


-- | Whether a build had uncommitted changes, as its @BUILD.txt@ says.
data BuildState
    = Clean
    | -- | Not clean: the word the file gives (such as @dirty:abc@).
      Unclean Text
    deriving stock (Eq, Show)


-- | Read an install's @BUILD.txt@: its first line is
-- @larp <branch> <sha> <state> - built ...@; a line
-- @bin/larp.exe SHA-256 <hex>@ records the exe.
parseInstallBuild :: Text -> Either Text InstallBuild
parseInstallBuild text = case T.lines text of
    line1 : rest
        | "larp" : _ : sha : state : "-" : "built" : _ <- T.words line1
        , Right builtFrom <- mkSha sha
        , T.length sha == 40 ->
            Right
                InstallBuild
                    { builtFrom
                    , buildState = if state == "clean" then Clean else Unclean state
                    , recordedExe = case [h | l <- rest, Just h <- [T.stripPrefix "bin/larp.exe SHA-256 " l]] of
                        h : _ -> either (const Nothing) Just $ parseSha256 (T.toLower h)
                        [] -> Nothing
                    , firstLine = line1
                    }
    line1 : _ -> Left $ "BUILD.txt's first line is not 'larp <branch> <sha> clean - built ...': " <> line1
    [] -> Left "BUILD.txt is empty"


-- | The install is play's build: clean, its exe the one recorded, its
-- commit's tree play's (the last argument).
judgeInstall :: BranchName -> Sha -> InstallBuild -> Sha256 -> Bool -> Either Text ()
judgeInstall branch commit build now sameTree
    | Unclean how <- build.buildState = Left $ "the played build is " <> how <> " (built with uncommitted changes); refusing"
    | isNothing build.recordedExe = Left "BUILD.txt has no 'bin/larp.exe SHA-256' line"
    | build.recordedExe /= Just now =
        Left $
            "the installed bin/larp.exe SHA-256 is "
                <> renderSha256 now
                <> ", not the "
                <> maybe "" renderSha256 build.recordedExe
                <> " BUILD.txt recorded"
    | not sameTree =
        Left $
            "the played build's tree ("
                <> renderSha build.builtFrom
                <> ") is not "
                <> branch.unBranchName
                <> "'s tree ("
                <> renderSha commit
                <> "); play changed since it was installed"
    | otherwise = Right ()


-- | Neither the snapshot branch nor its tag is on the fork.
snapshotAbsent :: (Steps es) => PublishSettings -> Names -> Run es ()
snapshotAbsent s names = do
    branch <- absent $ getBranchCommit s.site.fork names.snapshot
    tag <- absent $ getTagCommit s.site.fork names.tag
    let found = ["the branch " <> names.snapshot.unBranchName | isJust branch] <> ["the tag " <> names.tag.unTag | isJust tag]
    unless (null found) $ throwE $ Refused $ "already on " <> renderRepoRef s.site.fork <> ": " <> T.intercalate ", " found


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


-- | Upstream's release's one Linux UPDATE zip, kept only if its checksums
-- vouch for it, in the out folder's @base/@.
fetchBaseZip :: (Steps es) => PublishSettings -> Tag -> Run es FilePath
fetchBaseZip s release = do
    let into = s.out </> "base"
    fileOp $ makeDirectory into
    result <- lift $ fetchBase FetchInput {repo = s.site.upstream, tag = release, into, kinds = UpdateZip :| [], spec = s.spec}
    case result of
        Right (one :| _) -> pure $ verifiedPath one.file
        Left failure -> throwE $ case fetchExitCode failure of
            3 ->
                Refused $
                    "upstream ("
                        <> renderRepoRef s.site.upstream
                        <> ") has no release "
                        <> release.unTag
                        <> " on "
                        <> s.site.web
                        <> " with one Linux UPDATE zip and a checksum for it ("
                        <> describeFetchBaseError failure
                        <> ")"
            4 -> Refused $ "the Linux UPDATE zip of upstream's release " <> release.unTag <> " does not match its checksums; refusing (" <> describeFetchBaseError failure <> ")"
            _ -> Broken $ "cannot fetch the Linux UPDATE zip of upstream's release " <> release.unTag <> " from " <> s.site.web <> ": " <> describeFetchBaseError failure


-- | The commit a zip's @Larp/BUILD.txt@ names.
zipBuildCommitOf :: (Steps es) => FilePath -> Run es (Maybe Sha)
zipBuildCommitOf zip' = do
    bytes <- ExceptT $ first (\e -> Refused $ "cannot read Larp/BUILD.txt in " <> T.pack (takeFileName zip') <> ": " <> describeArchiveFailure e) <$> readEntry zip' "Larp/BUILD.txt"
    pure $ zipBuildCommit $ TE.decodeLatin1 bytes


-- | The @Commit:@ line of an upstream @BUILD.txt@.
zipBuildCommit :: Text -> Maybe Sha
zipBuildCommit text = case [c | l <- T.lines (T.filter (/= '\r') text), Just c <- [T.stripPrefix "Commit: " l]] of
    c : _ -> either (const Nothing) Just $ mkSha c
    [] -> Nothing


------------------------------------------------------------------------
-- inputs

stepInputs :: (Steps es) => PublishInput -> Run es [Text]
stepInputs input = do
    let s = input.settings
    state <- loadState input
    when ((state.play == NotPlayed) /= input.flags.unplayed) $
        throwE $
            Refused $
                "the check step ran with UNPLAYED=" <> (if state.play == NotPlayed then "1" else "0") <> ": run inputs with the same --unplayed"
    let names = stateNames state
    listText <- utf8 s.listFile =<< fileOp (readBytes s.listFile)
    list <- refuseLeft $ parsePlayList listText
    switchesText <- utf8 s.switchesFile =<< fileOp (readBytes s.switchesFile)
    template <- fileOp $ readBytes s.templateFile
    facts <-
        ExceptT $
            first (Refused . describeChangesError)
                <$> gatherFacts
                    ChangesInput
                        { site = s.site
                        , owner = s.owner
                        , agent = s.agent
                        , release = state.release
                        , baseCommit = state.baseCommit
                        , commit = state.played
                        , snapshot = names.snapshot
                        , list
                        , switchesName = T.pack s.switchesFile
                        , switchesText
                        , cacheRules = s.spec.cacheRules
                        }
    lead <- forM input.flags.lead $ \file -> do
        exists <- lift $ pathExists file
        unless exists $ throwE $ Refused $ "--lead names no file: " <> T.pack file
        text <- utf8 file =<< fileOp (readBytes file)
        when (T.null $ T.strip text) $ throwE $ Refused $ "the lead " <> T.pack file <> " is blank"
        case notifyProblems text of
            [] -> pure ()
            problems -> throwE $ Refused $ "the lead would notify upstream: " <> T.intercalate "; " problems
        refuseAll $ ownWords s "the lead" text
        pure text
    let records =
            [ ("release.env", TE.encodeUtf8 $ releaseEnv state, False)
            , ("facts.json", encodeFacts facts, False)
            , ("forge.env", TE.encodeUtf8 $ hostRecord s, False)
            , ("INSTALL.md", template, False)
            , ("larp-tools.txt", TE.encodeUtf8 $ "larp-tools " <> s.toolVersion <> "\n", False)
            ]
                <> [("lead.md", TE.encodeUtf8 text, False) | Just text <- [lead]]
        dir = s.out </> "inputs"
    refuseAll $ concat [termProblems s.site.web s.terms (T.pack name) (TE.decodeUtf8Lenient bytes) | (name, bytes, _) <- records]
    lift $ removeTree dir
    forM_ records $ \(name, bytes, exec) -> fileOp $ writeBytes (dir </> name) bytes exec
    let parent = maybe state.played (.oldTip) state.update
        subject = "Release inputs for " <> names.snapshot.unBranchName <> maybe "" (const " (update)") state.update
    commit <-
        gitWrite "the inputs commit" $
            writeInputsCommit
                InputsCommit
                    { treeOf = state.played
                    , parent
                    , files = [InputFile {path = s.spec.inputsDir <> "/" <> T.pack name, bytes, executable = exec} | (name, bytes, exec) <- records]
                    , message = subject
                    , time = floor $ utcTimeToPOSIXSeconds $ stampTime state.stamp
                    , scratchIndex = s.out </> "inputs.index"
                    }
    fileOp $ writeBytes (s.out </> "facts.json") (encodeFacts $ retarget commit facts) False
    writeState s state {inputs = Just Inputs {commit, packaged = Nothing}}
    pure ["inputs: " <> renderSha commit <> " (on " <> renderSha parent <> ")"]


-- | @release.env@: the snapshot's names and what it is built from.
releaseEnv :: State -> Text
releaseEnv state =
    T.unlines
        [ k <> "=" <> shellQuote v
        | (k, v) <-
            [ ("TIME", renderStamp state.stamp)
            , ("SNAPSHOT", names.snapshot.unBranchName)
            , ("TAG", names.tag.unTag)
            , ("RELEASE", state.release.unTag)
            , ("PLAYED", renderSha state.played)
            , ("BASE_COMMIT", renderSha state.baseCommit)
            , ("ZIP", names.zipName)
            , ("TITLE", names.title)
            , ("UNPLAYED", if state.play == NotPlayed then "1" else "0")
            , ("SHADERS", case state.shaders of Official -> "official"; Built -> "built")
            ]
        ]
  where
    names = stateNames state


-- | @forge.env@: the host the release was made on, as a record.
hostRecord :: PublishSettings -> Text
hostRecord s =
    T.unlines
        [ k <> "=" <> shellQuote v
        | (k, v) <-
            [ ("FORGE_URL", s.site.web)
            , ("UPSTREAM", renderRepoRef s.site.upstream)
            , ("FORK", renderRepoRef s.site.fork)
            , ("FORK_REMOTE", s.forkRemote)
            , ("FORGE_USER", s.gitUser.unLogin)
            , ("BRANCH_OWNER", s.owner)
            , ("NUMBER_SHIFT_FROM", shiftText $ shiftFrom s.site.shift)
            , ("NUMBER_SHIFT_BY", shiftText $ shiftBy s.site.shift)
            , ("LARP_TOOLS_HOST", s.hostId.unHostId)
            ]
        ]
  where
    shiftText n = if shiftBy s.site.shift == 0 then "" else T.pack (show n)


------------------------------------------------------------------------
-- package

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


------------------------------------------------------------------------
-- notes

stepNotes :: (Steps es) => PublishInput -> Run es [Text]
stepNotes input = do
    let s = input.settings
    state <- loadState input
    packaged <- maybe (throwE $ Refused "no zip in the out folder; run the package step first") pure (state.inputs >>= (.packaged))
    let names = stateNames state
        zipPath = s.out </> T.unpack names.zipName
    zipThere <- lift $ pathExists zipPath
    unless zipThere $ throwE $ Refused "no zip in the out folder; run the package step first"
    facts <- readFacts s
    template <- utf8 s.templateFile =<< fileOp (readBytes s.templateFile)
    let leadFile = s.out </> "inputs" </> "lead.md"
    hasLead <- lift $ pathExists leadFile
    lead <- if hasLead then Just <$> (utf8 leadFile =<< fileOp (readBytes leadFile)) else pure Nothing
    zipSha <- fileOp $ hashFile zipPath
    let rendering =
            Rendering
                { site = s.site
                , facts
                , testing = stateTesting state
                , template
                , zipName = names.zipName
                , exeSha = packaged.exeSha
                , officialZip = packaged.officialZip
                }
    body <- refuseLeft $ first describeNotesError $ notesBody rendering lead zipSha
    refuseAll $
        termProblems s.site.web s.terms "notes.md" body
            <> concat [ownWords s what text | (what, text) <- ownTexts template lead facts]
    let path = s.out </> "notes.md"
    fileOp $ writeBytes path (TE.encodeUtf8 body) False
    pure ["notes: " <> T.pack path]


-- | Our own words in a release: the template, the lead, the switches'
-- texts, our commits' subjects.
ownTexts :: Text -> Maybe Text -> Facts -> [(Text, Text)]
ownTexts template lead facts =
    [("the install template", template)]
        <> [("the lead", l) | Just l <- [lead]]
        <> concat [switchTexts sw | sw <- facts.switches]
        <> concat [changeTexts c | c <- facts.changes]
  where
    switchTexts sw = case sw.kind of
        Undo area -> [("the switch for " <> sw.variable, area)]
        Try what watch -> [("the switch for " <> sw.variable, what <> " " <> watch)]
    changeTexts = \case
        ExtraChange subjects -> [("an extra change's subject", subject) | subject <- toListNE subjects]
        PullChange {extra = Just (Plus subject)} -> [("a line's subject", subject)]
        _ -> []
    toListNE (x :| xs) = x : xs


ownWords :: PublishSettings -> Text -> Text -> [Text]
ownWords s = ownWordProblems [s.owner, s.gitUser.unLogin, s.site.fork.owner.unOwner]


------------------------------------------------------------------------
-- push

stepPush :: (Steps es) => PublishInput -> Run es [Text]
stepPush input = do
    let s = input.settings
    state <- loadState input
    inputs <- maybe (throwE $ Refused "no inputs commit in publish.env; run the inputs step first") pure state.inputs
    let names = stateNames state
    case state.update of
        Just u -> snapshotUnmoved s names u inputs.commit False
        Nothing -> snapshotAbsent s names
    if input.flags.dryRun
        then
            pure
                [ "push: dry run; without --dry-run it pushes the snapshot branch (on the forge, the token as a header):"
                , pushCommandLine s.repo s.forkRemote inputs.commit names.snapshot
                ]
        else do
            url <- git "remote get-url" $ remoteUrl s.forkRemote
            auth <-
                if (s.site.web <> "/") `T.isPrefixOf` url
                    then maybe (throwE $ Refused $ "no token for " <> s.hostId.unHostId <> ": the push to " <> url <> " needs it") (pure . Just) s.pushAuth
                    else pure Nothing
            gitWrite ("the push of " <> names.snapshot.unBranchName <> " to " <> s.forkRemote) $
                pushBranch Push {remote = s.forkRemote, commit = inputs.commit, branch = names.snapshot, auth}
            got <- lift $ getBranchCommit s.site.fork names.snapshot
            case got of
                Right c | c == inputs.commit -> pure ()
                Right c -> throwE $ PushedWrong $ "after the push, " <> renderRepoRef s.site.fork <> " has " <> names.snapshot.unBranchName <> " at " <> renderSha c <> ", not " <> renderSha inputs.commit
                Left failure -> throwE $ PushedWrong $ "after the push, " <> names.snapshot.unBranchName <> " cannot be read back: " <> describeApiFailure failure
            pure
                [ "push: "
                    <> names.snapshot.unBranchName
                    <> " is on "
                    <> s.forkRemote
                    <> " at "
                    <> renderSha inputs.commit
                    <> ": "
                    <> s.site.web
                    <> "/"
                    <> renderRepoRef s.site.fork
                    <> "/src/branch/"
                    <> names.snapshot.unBranchName
                ]


-- | The push, as a command a person could run.
pushCommandLine :: FilePath -> Text -> Sha -> BranchName -> Text
pushCommandLine repo remote commit branch =
    T.unwords $ map shellQuote ["git", "-C", T.pack repo, "push", remote, renderSha commit <> ":refs/heads/" <> branch.unBranchName]


-- | --update: the branch and the tag on the fork are where check saw them
-- (for the release step, the branch may be at the new inputs commit).
snapshotUnmoved :: (Steps es) => PublishSettings -> Names -> UpdateOf -> Sha -> Bool -> Run es ()
snapshotUnmoved s names u commit releasing = do
    tip <- absent $ getBranchCommit s.site.fork names.snapshot
    unless (tip == Just u.oldTip || (releasing && tip == Just commit)) $
        throwE $
            Refused $
                "--update: " <> renderRepoRef s.site.fork <> " has " <> names.snapshot.unBranchName <> " at '" <> maybe "nothing" renderSha tip <> "', not " <> renderSha u.oldTip <> " as at the check step"
    tag <- absent $ getTagCommit s.site.fork names.tag
    unless (tag == Just u.tagCommit) $
        throwE $
            Refused $
                "--update: " <> renderRepoRef s.site.fork <> " has the tag " <> names.tag.unTag <> " at '" <> maybe "nothing" renderSha tag <> "', not " <> renderSha u.tagCommit <> " as at the check step"


------------------------------------------------------------------------
-- release

stepRelease :: (Steps es) => PublishInput -> Run es [Text]
stepRelease input = do
    let s = input.settings
    state <- loadState input
    let names = stateNames state
        zipPath = s.out </> T.unpack names.zipName
        notesPath = s.out </> "notes.md"
    (inputs, packaged) <- case state.inputs of
        Just i | Just p <- i.packaged -> pure (i, p)
        _ -> throwE $ Refused "no zip or notes in the out folder; run package and notes first"
    haveNotes <- lift $ pathExists notesPath
    haveZip <- lift $ pathExists zipPath
    unless (haveNotes && haveZip) $ throwE $ Refused "no zip or notes in the out folder; run package and notes first"
    body <- utf8 notesPath =<< fileOp (readBytes notesPath)
    case notifyProblems body of
        [] -> pure ()
        problems -> throwE $ Refused $ "notes.md would notify upstream: " <> T.intercalate "; " problems
    refuseAll $ termProblems s.site.web s.terms "notes.md" body
    let wanted =
            Wanted
                { fork = s.site.fork
                , author = s.gitUser
                , tag = names.tag
                , title = names.title
                , body
                , zipFile = zipPath
                , commit = inputs.commit
                }
    case state.update of
        Nothing -> do
            tag <- absent $ getTagCommit s.site.fork names.tag
            when (isJust tag) $ throwE $ Refused $ "already on " <> renderRepoRef s.site.fork <> ": the tag " <> names.tag.unTag
            branch <- absent $ getBranchCommit s.site.fork names.snapshot
            if input.flags.dryRun
                then
                    pure
                        [ "release: dry run; "
                            <> names.snapshot.unBranchName
                            <> " on "
                            <> renderRepoRef s.site.fork
                            <> ": "
                            <> maybe "not there yet (push first)" renderSha branch
                            <> "; without --dry-run it creates the release "
                            <> names.tag.unTag
                            <> " ("
                            <> names.title
                            <> ") at "
                            <> names.snapshot.unBranchName
                            <> " ("
                            <> renderSha inputs.commit
                            <> "), uploads "
                            <> names.zipName
                            <> " and reads it back against notes.md and the zip"
                        ]
                else do
                    unless (branch == Just inputs.commit) $
                        throwE $
                            Refused $
                                renderRepoRef s.site.fork
                                    <> " has "
                                    <> names.snapshot.unBranchName
                                    <> " at '"
                                    <> maybe "nothing" renderSha branch
                                    <> "', not the inputs commit "
                                    <> renderSha inputs.commit
                                    <> ": run the push step first"
                    outcome <- ExceptT $ first (ReleaseFailed CreateRelease names.tag) <$> releaseCreate CreateInput {wanted, branch = names.snapshot}
                    released outcome state inputs packaged
        Just u -> do
            snapshotUnmoved s names u inputs.commit True
            under <- git "merge-base" $ isAncestorOf u.tagCommit inputs.commit
            unless under $ throwE $ Refused $ "--update: the tag's commit " <> renderSha u.tagCommit <> " is not under the inputs commit " <> renderSha inputs.commit
            same <- git "diff" $ treesMatchOutside u.tagCommit inputs.commit [s.spec.inputsDir]
            unless same $
                throwE $
                    Refused $
                        "--update: the tree of the inputs commit " <> renderSha inputs.commit <> " is not the tag's (" <> renderSha u.tagCommit <> ") outside " <> s.spec.inputsDir
            branch <- absent $ getBranchCommit s.site.fork names.snapshot
            if input.flags.dryRun
                then
                    pure
                        [ "release: dry run; --update of release "
                            <> showId u.releaseId
                            <> " (tag "
                            <> names.tag.unTag
                            <> " stays at "
                            <> renderSha u.tagCommit
                            <> "); "
                            <> names.snapshot.unBranchName
                            <> " on "
                            <> renderRepoRef s.site.fork
                            <> ": "
                            <> maybe "nothing" renderSha branch
                            <> "; without --dry-run it uploads "
                            <> names.zipName
                            <> ", deletes the old assets, replaces title and body, and reads it back"
                        ]
                else do
                    unless (branch == Just inputs.commit) $
                        throwE $
                            Refused $
                                renderRepoRef s.site.fork
                                    <> " has "
                                    <> names.snapshot.unBranchName
                                    <> " at '"
                                    <> maybe "nothing" renderSha branch
                                    <> "', not the inputs commit "
                                    <> renderSha inputs.commit
                                    <> ": run the push step first"
                    outcome <-
                        ExceptT $
                            first (ReleaseFailed UpdateRelease names.tag)
                                <$> releaseUpdate
                                    UpdateInput
                                        { wanted
                                        , branch = names.snapshot
                                        , repoDir = s.repo
                                        , inputsDir = s.spec.inputsDir
                                        , expectedId = Just u.releaseId
                                        }
                    tagNow <- absent $ getTagCommit s.site.fork names.tag
                    unless (tagNow == Just u.tagCommit) $
                        throwE $
                            TagMoved $
                                "the tag " <> names.tag.unTag <> " moved from " <> renderSha u.tagCommit <> "; check release " <> showId u.releaseId <> " by hand"
                    released outcome state inputs packaged
  where
    released outcome state inputs packaged = do
        let s = input.settings
            rid = case outcome of
                Created r -> r.releaseId
                Updated r _ _ -> r.releaseId
                Verified r -> r.releaseId
        writeState s state {inputs = Just inputs {packaged = Just packaged {released = Just rid}}}
        pure ["release: " <> renderReleaseOutcome s.baseUrl s.site.fork outcome]


------------------------------------------------------------------------
-- The state and the flags

-- | The state the check step left, with the flags' rules checked.
loadState :: (Steps es) => PublishInput -> Run es State
loadState input = do
    let path = input.settings.out </> "publish.env"
    exists <- lift $ pathExists path
    unless exists $ throwE $ Refused $ "no " <> T.pack path <> "; run the check step first"
    text <- utf8 path =<< fileOp (readBytes path)
    state <- either (throwE . Broken . ("publish.env: " <>)) pure $ parseState text
    refuseLeft $ flagRules input.step input.flags state
    pure state


-- | This run's @--update@ and @--unplayed@ against the state: a later
-- step may say them only for a snapshot the check step made so, and push
-- and release (public) must say them for one.
flagRules :: Step -> PublishFlags -> State -> Either Text ()
flagRules step flags state
    | flags.update && isNothing state.update = Left "--update, but the check step ran without it: this snapshot makes a new release"
    | Just u <- state.update
    , not flags.update
    , public =
        Left $ "the check step ran with --update: this updates release " <> showId u.releaseId <> "; say --update to " <> stepName <> " it as such"
    | flags.unplayed && state.play /= NotPlayed = Left "--unplayed, but the check step ran without it: this snapshot is of the played install"
    | state.play == NotPlayed && not flags.unplayed && public =
        Left $ "the check step ran with --unplayed: this snapshot was not tested locally; say --unplayed to " <> stepName <> " it as such"
    | otherwise = Right ()
  where
    public = step `elem` [PushStep, ReleaseStep]
    stepName = case step of
        PushStep -> "push"
        _ -> "release"


writeState :: (Steps es) => PublishSettings -> State -> Run es ()
writeState s state = fileOp $ writeBytes (s.out </> "publish.env") (TE.encodeUtf8 $ renderState state) False


readFacts :: (Steps es) => PublishSettings -> Run es Facts
readFacts s = do
    bytes <- fileOp $ readBytes (s.out </> "facts.json")
    either (throwE . Broken . ("facts.json: " <>) . T.pack) pure $ decodeFacts bytes


------------------------------------------------------------------------
-- Helpers

git :: Text -> Eff es (Either GitFailure a) -> Run es a
git what call = ExceptT $ first (\e -> Broken $ "git " <> what <> ": " <> describeGitFailure e) <$> call


gitWrite :: Text -> Eff es (Either GitFailure a) -> Run es a
gitWrite what call = ExceptT $ first (\e -> Broken $ what <> " failed: " <> describeGitFailure e) <$> call


fileOp :: Eff es (Either FileFailure a) -> Run es a
fileOp call = ExceptT $ first (Broken . describeFileFailure) <$> call


archive :: Eff es (Either ArchiveFailure a) -> Run es a
archive call = ExceptT $ first (Broken . describeArchiveFailure) <$> call


-- | A read where 'NotFound' is an answer.
absent :: Eff es (Either ApiFailure a) -> Run es (Maybe a)
absent call =
    lift call >>= \case
        Right a -> pure $ Just a
        Left (NotFound _) -> pure Nothing
        Left other -> throwE $ Broken $ "cannot read the forge: " <> describeApiFailure other


resolved :: Text -> Maybe a -> Run es a
resolved why = maybe (throwE $ Refused why) pure


refuseLeft :: Either Text a -> Run es a
refuseLeft = either (throwE . Refused) pure


refuseAll :: [Text] -> Run es ()
refuseAll = \case
    [] -> pure ()
    problems -> throwE $ Refused $ "public text: " <> T.intercalate "; " problems


utf8 :: FilePath -> ByteString -> Run es Text
utf8 path bytes = either (const $ throwE $ Refused $ T.pack path <> " is not UTF-8") pure $ TE.decodeUtf8' bytes


showId :: ReleaseId -> Text
showId rid = T.pack $ show rid.unReleaseId
