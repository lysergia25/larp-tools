{- | The base release and the played install as @check@ and @package@ read
them: the played install judged, upstream's UPDATE zip fetched and
verified, and the commit a zip's @BUILD.txt@ names.
-}
module LarpTools.Publish.Internal.Base
    ( checkPlayed
    , checkTestBuild
    , fetchBaseZip
    , zipBuildCommitOf
    , zipBuildCommit
    ) where

import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import System.FilePath (takeFileName, (</>))

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Archive (describeArchiveFailure, readEntry)
import LarpTools.Files (hashFile, makeDirectory, pathExists, readBytes)
import LarpTools.Forge.Types (BranchName (..), Sha, Tag (..), mkSha, renderRepoRef, renderSha)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.InstallBuild (InstallBuild (..), judgeBuild, judgeInstall, parseInstallBuild)
import LarpTools.Publish.Internal (Run, Steps, fileOp, git, refuseLeft, utf8)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.Types (PublishSettings (..))
import LarpTools.Release.AssetKind (AssetKind (..))
import LarpTools.Release.Checksum (verifiedPath)
import LarpTools.Release.FetchBase (FetchInput (..), Fetched (..), describeFetchBaseError, fetchBase, fetchExitCode)
import LarpTools.Release.Sha256 (Sha256)
import LarpTools.Repo (resolveCommit, resolveTree)


-- | The played install is play: an install-play.sh build of play's tree,
-- clean, its @larp.exe@ the one it recorded. Its @larp.exe@'s SHA-256,
-- and the commit it was built from.
checkPlayed :: (Steps es) => PublishSettings -> Sha -> Run es (Sha256, Sha)
checkPlayed s commit = do
    (build, now) <- readInstall s
    builtTree <-
        git "rev-parse" (resolveCommit (renderSha build.builtFrom)) >>= \case
            Nothing -> throwE $ Refused $ "the played commit " <> renderSha build.builtFrom <> " is not in " <> T.pack s.repo
            Just c -> git "rev-parse" $ resolveTree c
    playTree <- git "rev-parse" $ resolveTree commit
    refuseLeft $ judgeInstall s.playBranch commit build now (builtTree == playTree)
    pure (now, build.builtFrom)


-- | The install (@--play@) is a test build: an install-play.sh build of
-- any branch, clean, its @larp.exe@ the one it recorded, its commit in the
-- repository. What its @BUILD.txt@ says, and its @larp.exe@'s SHA-256.
checkTestBuild :: (Steps es) => PublishSettings -> Run es (InstallBuild, Sha256)
checkTestBuild s = do
    (build, now) <- readInstall s
    refuseLeft $ judgeBuild build now
    found <- git "rev-parse" $ resolveCommit (renderSha build.builtFrom)
    unless (found == Just build.builtFrom) $
        throwE $
            Refused $
                "the installed build's commit " <> renderSha build.builtFrom <> " (" <> build.builtBranch.unBranchName <> ") is not in " <> T.pack s.repo <> ": fetch it first"
    pure (build, now)


-- | The install's @BUILD.txt@, and its @larp.exe@ hashed now.
readInstall :: (Steps es) => PublishSettings -> Run es (InstallBuild, Sha256)
readInstall s = do
    dir <- maybe (throwE $ Refused "no played install: give --play DIR or [publish] played-install") pure s.playDir
    let buildFile = dir </> "BUILD.txt"
    exists <- lift $ pathExists buildFile
    unless exists $ throwE $ Refused $ "no BUILD.txt in " <> T.pack dir <> ": not an install-play.sh install"
    text <- utf8 buildFile =<< fileOp (readBytes buildFile)
    build <- refuseLeft $ parseInstallBuild text
    now <- fileOp $ hashFile (dir </> "bin" </> "larp.exe")
    pure (build, now)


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
