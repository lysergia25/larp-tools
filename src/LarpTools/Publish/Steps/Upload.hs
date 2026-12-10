{- | @publish upload@: a test build's zip as a version of the fork owner's
generic package @larp-test@, downloaded again without the token and
compared, then the download URL and the quota.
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
import LarpTools.Forge.Effect.PackageWrites (putPackageFile)
import LarpTools.Forge.Effect.Packages (getQuota, listPackageVersions)
import LarpTools.Forge.Effect.Refs (getBranchCommit)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Http (describeDownloadFailure, mkDownloadUrl)
import LarpTools.Forge.Package (PackageEntry (..), PackageName (..), PackageVersion (..), packageFileUrl, quotaLines)
import LarpTools.Forge.Types (BranchName (..), Owner (..), RepoRef (..), renderRepoRef, renderSha)
import LarpTools.Forge.WriteFailure (classifyWrite)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.Internal (Run, Steps, fileOp, loadState)
import LarpTools.Publish.Internal.Snapshot (versionAbsent)
import LarpTools.Publish.Markup (Site (..), branchUrl)
import LarpTools.Publish.PlayList (Names (..))
import LarpTools.Publish.State (Inputs (..), State (..), TesterOf (..), stateNames, stateTestVersion)
import LarpTools.Publish.Tester (renderTestVersion, testPackage)
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Release.Sha256 (renderSha256)


-- | @upload@: the test build's zip in the registry, read back.
stepUpload :: forall es. (Steps es) => PublishInput -> Run es [Text]
stepUpload input = do
    let s = input.settings
        owner = s.site.fork.owner
    state <- loadState input
    (tester, testV) <- case (state.tester, stateTestVersion state) of
        (Just t, Just v) -> pure (t, v)
        _ -> throwE $ Refused "upload is a test build's step; this snapshot is for a release"
    unless (any ((/= Nothing) . (.packaged)) state.inputs) $ throwE $ Refused "no zip in the out folder; run the package step first"
    let names = stateNames state
        zipPath = s.out </> T.unpack names.zipName
        version = renderTestVersion testV
        url = packageFileUrl s.baseUrl owner testPackage version names.zipName
        what = testPackage.unPackageName <> " " <> version.unPackageVersion
    zipThere <- lift $ pathExists zipPath
    unless zipThere $ throwE $ Refused "no zip in the out folder; run the package step first"
    zipSha <- fileOp $ hashFile zipPath
    size <- fileOp $ fileSize zipPath
    versionAbsent s testV
    sourceLine <- source s tester state
    if input.flags.dryRun
        then do
            quota <- quotaText
            pure $
                [ "upload: dry run; without --dry-run it uploads "
                    <> names.zipName
                    <> " ("
                    <> T.pack (show size)
                    <> " bytes, SHA-256 "
                    <> renderSha256 zipSha
                    <> ") as "
                    <> what
                    <> " of "
                    <> owner.unOwner
                    <> ", downloads "
                    <> url
                    <> " without the token and compares its SHA-256"
                , sourceLine
                ]
                    <> quota
        else do
            put <- lift $ putPackageFile owner testPackage version names.zipName zipPath
            either (throwE . UploadFailed . classifyWrite) pure put
            let wrong :: Text -> Run es a
                wrong why = throwE $ UploadedWrong $ "uploaded " <> what <> ", but " <> why <> ": check it by hand, or remove it (larp-tools package rm " <> version.unPackageVersion <> ")"
            downloadUrl <- either (\why -> wrong $ "its URL is not one to download: " <> why) pure $ mkDownloadUrl url
            lift (hashDownload downloadUrl) >>= \case
                Left failure -> wrong $ "its download failed: " <> describeDownloadFailure failure
                Right got
                    | got /= zipSha -> wrong $ url <> " serves SHA-256 " <> renderSha256 got <> ", not the zip's " <> renderSha256 zipSha
                    | otherwise -> pure ()
            quota <- quotaText
            listed <- lift $ listPackageVersions owner testPackage
            pure $
                [ "upload: " <> what <> " (" <> T.pack (show size) <> " bytes) is in " <> owner.unOwner <> "'s package registry"
                , "upload: read back without the token: SHA-256 " <> renderSha256 zipSha <> " matches the zip"
                , "upload: download: " <> url
                , sourceLine
                ]
                    <> quota
                    <> [ case listed of
                            Right entries ->
                                "upload: "
                                    <> testPackage.unPackageName
                                    <> " holds "
                                    <> T.pack (show $ length entries)
                                    <> " version(s): "
                                    <> T.intercalate ", " [e.version.unPackageVersion | e <- entries]
                            Left failure -> "upload: WARN: cannot list " <> testPackage.unPackageName <> "'s versions: " <> describeApiFailure failure
                       ]


-- | Whether the fork has the build's branch at its commit, so that the
-- Source link in @BUILD.txt@ shows the code built. Not a gate: pushing is
-- a person's call, and a branch the host will not show (a challenge on
-- its branch reads) is a warning too.
source :: (Steps es) => PublishSettings -> TesterOf -> State -> Run es Text
source s tester state = do
    tip <- lift $ getBranchCommit s.site.fork tester.branch
    let branch = tester.branch.unBranchName
        fork = renderRepoRef s.site.fork
    pure $ case tip of
        Left (NotFound _) -> "upload: WARN: " <> fork <> " has no branch " <> branch <> ": BUILD.txt's Source link is dead until it is pushed"
        Left failure -> "upload: WARN: cannot read " <> branch <> " on " <> fork <> " (" <> describeApiFailure failure <> "): check BUILD.txt's Source link by hand"
        Right c
            | c == state.played -> "upload: source: " <> branch <> " is on " <> fork <> " at the build's commit: " <> branchUrl s.site branch
            | otherwise ->
                "upload: WARN: "
                    <> fork
                    <> " has "
                    <> branch
                    <> " at "
                    <> renderSha c
                    <> ", not the build's "
                    <> renderSha state.played
                    <> ": BUILD.txt's Source link shows other code until the build's commit is pushed"


-- | The quota lines; a host without quotas says so, and a failed read is
-- a warning.
quotaText :: (Steps es) => Run es [Text]
quotaText =
    lift getQuota >>= \case
        Right q -> pure $ map ("upload: " <>) $ quotaLines (Just q)
        Left (NotFound _) -> pure $ map ("upload: " <>) $ quotaLines Nothing
        Left failure -> pure ["upload: WARN: cannot read the quota: " <> describeApiFailure failure]
