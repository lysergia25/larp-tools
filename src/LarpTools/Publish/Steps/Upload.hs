{- | @publish upload@: a test build's zip where the host keeps test builds
("LarpTools.TestStore": a version of the fork owner's generic package
@larp-test@ on Forgejo, a pre-release of the fork on GitHub), downloaded
again without the token and compared, then the download URL and what
limits the store.
-}
module LarpTools.Publish.Steps.Upload
    ( stepUpload
    ) where

import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (throwE)
import Data.Text (Text)
import System.FilePath ((</>))

import Data.Text qualified as T

import LarpTools.Files (fileSize, hashFile, pathExists)
import LarpTools.Forge.Effect.Downloads (hashDownload)
import LarpTools.Forge.Effect.Refs (getBranchCommit)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Http (describeDownloadFailure, mkDownloadUrl)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Package (PackageName (..), PackageVersion (..), packageFileUrl)
import LarpTools.Forge.Release (ReleaseId (..))
import LarpTools.Forge.Types (BranchName (..), Owner (..), RepoRef (..), Tag (..), renderRepoRef, renderSha)
import LarpTools.Forge.WriteFailure (classifyWrite)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.Internal (Run, Steps, fileOp, loadState, refuseAll, testStore)
import LarpTools.Publish.Internal.Snapshot (versionAbsent)
import LarpTools.Publish.Markup (Site (..), branchUrl)
import LarpTools.Publish.PlayList (Names (..))
import LarpTools.Publish.PublicText (termProblems)
import LarpTools.Publish.State (Inputs (..), State (..), TesterOf (..), stateNames, stateTestVersion)
import LarpTools.Publish.Tester (TestBuild (..), TestRelease (..), renderTestVersion, testPackage, testReleaseNotes, testReleaseTitle)
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Release.Sha256 (renderSha256)
import LarpTools.TestStore
    ( PublishFailure (..)
    , Published (..)
    , TestStore
    , TestUpload (..)
    , buildName
    , limitLines
    , listTests
    , publishTest
    , readLimits
    )

import LarpTools.Styled (Styled, plain, warnLine)
import LarpTools.TestStore qualified as Store (StoredTest (..))


-- | @upload@: the test build's zip in the host's test store, read back.
stepUpload :: forall es. (Steps es) => PublishInput -> Run es [Styled]
stepUpload input = do
    let s = input.settings
        store = testStore s
    state <- loadState input
    (tester, testV) <- case (state.tester, stateTestVersion state) of
        (Just t, Just v) -> pure (t, v)
        _ -> throwE $ Refused "upload is a test build's step; this snapshot is for a release"
    unless (any ((/= Nothing) . (.packaged)) state.inputs) $ throwE $ Refused "no zip in the out folder; run the package step first"
    let names = stateNames state
        zipPath = s.out </> T.unpack names.zipName
        version = renderTestVersion testV
        what = buildName s.site.forge version
        release =
            TestRelease
                { name = tester.name
                , base = state.release
                , build = TestBuild {branch = tester.branch, commit = state.played}
                , source = branchUrl s.site tester.branch.unBranchName
                }
        up =
            TestUpload
                { version
                , zipName = names.zipName
                , zipPath
                , branch = tester.branch
                , title = testReleaseTitle release
                , notes = testReleaseNotes release
                }
        place = case s.site.forge of
            Forgejo -> "in " <> s.site.fork.owner.unOwner <> "'s package registry"
            GitHub -> "on " <> renderRepoRef s.site.fork <> ", tagged at " <> tester.branch.unBranchName
    let holder = case s.site.forge of
            Forgejo -> testPackage.unPackageName
            GitHub -> renderRepoRef s.site.fork <> "'s test pre-releases"
    zipThere <- lift $ pathExists zipPath
    unless zipThere $ throwE $ Refused "no zip in the out folder; run the package step first"
    zipSha <- fileOp $ hashFile zipPath
    size <- fileOp $ fileSize zipPath
    versionAbsent s testV
    sourceLine <- sourceCheck s tester state
    -- The notes are a fixed text with the build's names, as BUILD.txt is:
    -- the terms apply, as to every public text.
    case s.site.forge of
        Forgejo -> pure ()
        GitHub -> refuseAll $ termProblems s.site.web s.terms "the pre-release's notes" (up.title <> "\n" <> up.notes)
    if input.flags.dryRun
        then do
            limits <- limitText store
            let sending = names.zipName <> " (" <> T.pack (show size) <> " bytes, SHA-256 " <> renderSha256 zipSha <> ")"
            pure $
                [ plain $ case s.site.forge of
                    Forgejo ->
                        "upload: dry run; without --dry-run it uploads "
                            <> sending
                            <> " as "
                            <> what
                            <> " of "
                            <> s.site.fork.owner.unOwner
                            <> ", downloads "
                            <> packageFileUrl s.baseUrl s.site.fork.owner testPackage version names.zipName
                            <> " without the token and compares its SHA-256"
                    GitHub ->
                        "upload: dry run; without --dry-run it makes "
                            <> what
                            <> " "
                            <> place
                            <> ", attaches "
                            <> sending
                            <> ", downloads it again without the token and compares its SHA-256"
                , sourceLine
                ]
                    <> limits
        else do
            published <-
                lift (publishTest store up) >>= \case
                    Right p -> pure p
                    Left (NotPublished failure) -> throwE $ UploadFailed $ classifyWrite failure
                    Left (ReleaseWithoutZip rid tag failure) ->
                        throwE $
                            UploadedWrong $
                                "made the pre-release "
                                    <> tag.unTag
                                    <> " ("
                                    <> T.pack (show rid.unReleaseId)
                                    <> ") but could not attach the zip ("
                                    <> describeApiFailure failure
                                    <> "): remove it (larp-tools package rm "
                                    <> version.unPackageVersion
                                    <> ") and upload again"
            let wrong :: Text -> Run es a
                wrong why = throwE $ UploadedWrong $ "uploaded " <> what <> ", but " <> why <> ": check it by hand, or remove it (larp-tools package rm " <> version.unPackageVersion <> ")"
            downloadUrl <- either (\why -> wrong $ "its URL is not one to download: " <> why) pure $ mkDownloadUrl published.download
            lift (hashDownload downloadUrl) >>= \case
                Left failure -> wrong $ "its download failed: " <> describeDownloadFailure failure
                Right got
                    | got /= zipSha -> wrong $ published.download <> " serves SHA-256 " <> renderSha256 got <> ", not the zip's " <> renderSha256 zipSha
                    | otherwise -> pure ()
            limits <- limitText store
            listed <- lift $ listTests store
            pure $
                [ plain $ "upload: " <> what <> " (" <> T.pack (show size) <> " bytes) is " <> place
                , plain $ "upload: read back without the token: SHA-256 " <> renderSha256 zipSha <> " matches the zip"
                , plain $ "upload: download: " <> published.download
                , sourceLine
                ]
                    <> limits
                    <> [ case listed of
                            Right entries ->
                                plain $
                                    "upload: "
                                        <> holder
                                        <> " holds "
                                        <> T.pack (show $ length entries)
                                        <> " version(s): "
                                        <> T.intercalate ", " [e.version.unPackageVersion | e <- entries :: [Store.StoredTest]]
                            Left failure -> warnLine "upload" $ "cannot list " <> holder <> "'s versions: " <> describeApiFailure failure
                       ]


-- | Whether the fork has the build's branch at its commit. On Forgejo the
-- Source link in @BUILD.txt@ needs it, and it is a warning: pushing is a
-- person's call. On GitHub the pre-release's tag is made at the branch's
-- tip, so it is a gate.
sourceCheck :: (Steps es) => PublishSettings -> TesterOf -> State -> Run es Styled
sourceCheck s tester state = do
    tip <- lift $ getBranchCommit s.site.fork tester.branch
    let branch = tester.branch.unBranchName
        fork = renderRepoRef s.site.fork
        gate = s.site.forge == GitHub
        push = "push it first (git push " <> s.forkRemote <> " " <> branch <> "; the tag is made at its tip)"
    case tip of
        Left (NotFound _)
            | gate -> throwE $ Refused $ fork <> " has no branch " <> branch <> ": " <> push
            | otherwise -> pure $ warnLine "upload" $ fork <> " has no branch " <> branch <> ": BUILD.txt's Source link is dead until it is pushed"
        Left failure
            | gate -> throwE $ Broken $ "cannot read " <> branch <> " on " <> fork <> ": " <> describeApiFailure failure
            | otherwise -> pure $ warnLine "upload" $ "cannot read " <> branch <> " on " <> fork <> " (" <> describeApiFailure failure <> "): check BUILD.txt's Source link by hand"
        Right c
            | c == state.played -> pure $ plain $ "upload: source: " <> branch <> " is on " <> fork <> " at the build's commit: " <> branchUrl s.site branch
            | gate -> throwE $ Refused $ fork <> " has " <> branch <> " at " <> renderSha c <> ", not the build's " <> renderSha state.played <> ": " <> push
            | otherwise ->
                pure $
                    warnLine "upload" $
                        fork
                            <> " has "
                            <> branch
                            <> " at "
                            <> renderSha c
                            <> ", not the build's "
                            <> renderSha state.played
                            <> ": BUILD.txt's Source link shows other code until the build's commit is pushed"


-- | The store's limits; a failed read is a warning.
limitText :: (Steps es) => TestStore -> Run es [Styled]
limitText store =
    lift (readLimits store) >>= \case
        Right l -> pure $ map (plain . ("upload: " <>)) $ limitLines l
        Left failure -> pure [warnLine "upload" $ "cannot read the quota: " <> describeApiFailure failure]
