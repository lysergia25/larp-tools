{- | @publish release@: the release made (or updated) in process, read
back.
-}
module LarpTools.Publish.Steps.Release
    ( stepRelease
    ) where

import Control.Monad (unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.Bifunctor (first)
import Data.Maybe (isJust)
import Data.Text (Text)
import System.FilePath ((</>))

import Data.Text qualified as T

import LarpTools.Files (pathExists, readBytes)
import LarpTools.Forge.Effect.Refs (getBranchCommit, getTagCommit)
import LarpTools.Forge.Release (Release (..))
import LarpTools.Forge.Types (BranchName (..), Tag (..), renderRepoRef, renderSha)
import LarpTools.Publish.Error (PublishError (..), ReleaseCommand (..))
import LarpTools.Publish.Internal (Run, Steps, absent, fileOp, git, loadState, refuseAll, showId, utf8, writeState)
import LarpTools.Publish.Internal.Snapshot (snapshotUnmoved)
import LarpTools.Publish.Markup (Site (..), notifyProblems)
import LarpTools.Publish.PlayList (Names (..))
import LarpTools.Publish.PublicText (termProblems)
import LarpTools.Publish.State (Inputs (..), Packaged (..), State (..), UpdateOf (..), stateNames)
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Release.Publish (CreateInput (..), Outcome (..), UpdateInput (..), Wanted (..), releaseCreate, releaseUpdate, renderReleaseOutcome)
import LarpTools.Release.Spec (ReleaseSpec (..))
import LarpTools.Repo (isAncestorOf, treesMatchOutside)


-- | @release@: @release create@ (or @update@), in process.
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
