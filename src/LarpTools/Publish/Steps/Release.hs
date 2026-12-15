{- | @publish release@: the release made (or updated) in process, read
back; then the test builds its play holds are deleted from the fork
owner's package registry.
-}
module LarpTools.Publish.Steps.Release
    ( stepRelease
    ) where

import Control.Monad (forM, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.Bifunctor (first)
import Data.Functor ((<&>))
import Data.Maybe (isJust)
import System.FilePath ((</>))

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Files (pathExists, readBytes)
import LarpTools.Forge.Effect.Refs (getBranchCommit, getTagCommit)
import LarpTools.Forge.Error (describeApiFailure)
import LarpTools.Forge.Package (PackageVersion (..))
import LarpTools.Forge.Release (Release (..))
import LarpTools.Forge.Types (BranchName (..), Sha, Tag (..), renderRepoRef, renderSha)
import LarpTools.Publish.Error (PublishError (..), ReleaseCommand (..))
import LarpTools.Publish.Internal (Run, Steps, absent, fileOp, git, loadState, refuseAll, showId, testStore, utf8, writeState)
import LarpTools.Publish.Internal.Snapshot (snapshotUnmoved)
import LarpTools.Publish.Markup (Site (..), notifyProblems)
import LarpTools.Publish.PlayList (Names (..))
import LarpTools.Publish.PublicText (termProblems)
import LarpTools.Publish.State (Inputs (..), Packaged (..), State (..), UpdateOf (..), stateNames)
import LarpTools.Publish.Tester (Ancestry (..), PrunePlan (..), TestVersion (..), parseTestVersion, planPrune)
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Release.Publish (CreateInput (..), Outcome (..), UpdateInput (..), Wanted (..), releaseCreate, releaseUpdate, renderReleaseOutcome)
import LarpTools.Release.Spec (ReleaseSpec (..))
import LarpTools.Repo (isAncestorOf, resolveCommit, treesMatchOutside)
import LarpTools.Styled (Styled, plain, warnLine)
import LarpTools.TestStore (StoredTest (..), TestStore (..), buildName, deleteTest, deletionPlan, describeDeletion, listTests)


-- | @release@: @release create@ (or @update@), in process.
stepRelease :: (Steps es) => PublishInput -> Run es [Styled]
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
                    (<>)
                        [ plain $
                            "release: dry run; "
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
                        <$> pruneTests s state.played True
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
                    (<>)
                        [ plain $
                            "release: dry run; --update of release "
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
                        <$> pruneTests s state.played True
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
        pruned <- pruneTests s state.played False
        pure $ plain ("release: " <> renderReleaseOutcome s.baseUrl s.site.fork outcome) : pruned


-- | After a release (or, dry, before one): the test builds whose commit
-- the release's play holds are deleted (on GitHub with their tag, and
-- their branch when that is a test/ branch still at the build's commit:
-- "LarpTools.TestStore"); the rest are listed with why they stay.
-- Nothing here fails the release: a failed listing or delete is a
-- warning.
pruneTests :: (Steps es) => PublishSettings -> Sha -> Bool -> Run es [Styled]
pruneTests s played dry =
    lift (listTests store) >>= \case
        Left failure -> pure [warnLine "release" $ "cannot list the test builds: " <> describeApiFailure failure <> "; prune them by hand (larp-tools package list)"]
        Right [] -> pure ["release: test builds: none"]
        Right entries -> do
            found <- lift $ forM entries $ \e -> (e.version,) <$> ancestry e.version
            let plan = planPrune found
                byVersion = Map.fromList [(e.version, e) | e <- entries]
                kept = [plain $ "release: test build " <> buildName store.forge v <> " stays: " <> why | (v, why) <- plan.keeps]
                doomed = [e | v <- plan.deletes, Just e <- [Map.lookup v byVersion]]
            if dry
                then do
                    plans <- lift $ forM doomed $ \e -> (e,) <$> deletionPlan store e
                    pure $
                        [ plain $ case planned of
                            Right d -> "release: dry run; it deletes the test build " <> T.intercalate ", " (buildName store.forge e.version : describeDeletion d) <> " (its commit is in this play)"
                            Left failure -> "release: dry run; it deletes the test build " <> buildName store.forge e.version <> " (cannot read what it has: " <> describeApiFailure failure <> ")"
                        | (e, planned) <- plans
                        ]
                            <> kept
                else do
                    deleted <- lift $ forM doomed $ \e -> (e,) <$> deleteTest store e
                    pure $
                        concat
                            [ case result of
                                Right done ->
                                    plain ("release: deleted the test build " <> buildName store.forge e.version <> " (its commit is in this play)")
                                        : [plain $ "release: " <> line | line <- drop 1 done]
                                Left failure ->
                                    [ warnLine "release" $
                                        "cannot delete the test build "
                                            <> buildName store.forge e.version
                                            <> ": "
                                            <> describeApiFailure failure
                                            <> "; remove it by hand (larp-tools package rm "
                                            <> e.version.unPackageVersion
                                            <> ")"
                                    ]
                            | (e, result) <- deleted
                            ]
                            <> kept
  where
    store = testStore s
    ancestry version = case parseTestVersion version of
        Nothing -> pure NotTestVersion
        Just v ->
            resolveCommit v.commit12 >>= \case
                Right (Just c) ->
                    isAncestorOf c played <&> \case
                        Right True -> InRelease
                        Right False -> NotInRelease
                        Left _ -> UnknownCommit
                _ -> pure UnknownCommit
