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

With @--tester NAME@ the install is a test build ("LarpTools.Publish.Tester"):
check, inputs and package as above (the install of any branch on top of
play, clean; no inputs commit), then @upload@: the zip as a version of the
fork owner's generic package @larp-test@, read back without the token.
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
    , judgeBuild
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

import Control.Monad.Trans.Except (runExceptT)
import Effectful (Eff)

import LarpTools.Publish.Error (PublishError (..), ReleaseCommand (..), describePublishError, publishExitCode)
import LarpTools.Publish.InstallBuild (BuildState (..), InstallBuild (..), judgeBuild, judgeInstall, parseInstallBuild)
import LarpTools.Publish.Internal (Run, Steps, flagRules)
import LarpTools.Publish.Internal.Base (zipBuildCommit)
import LarpTools.Publish.Step (Step (..))
import LarpTools.Publish.Steps.Check (stepCheck)
import LarpTools.Publish.Steps.Inputs (hostRecord, releaseEnv, stepInputs)
import LarpTools.Publish.Steps.Notes (stepNotes)
import LarpTools.Publish.Steps.Package (stepPackage)
import LarpTools.Publish.Steps.Push (pushCommandLine, stepPush)
import LarpTools.Publish.Steps.Release (stepRelease)
import LarpTools.Publish.Steps.Upload (stepUpload)
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Styled (Styled, plain)


-- | Run a step (or all); the lines each step printed (a warning marked),
-- and the error that stopped them, if any.
runPublish :: (Steps es) => PublishInput -> Eff es ([Styled], Maybe PublishError)
runPublish input = go steps
  where
    steps = case input.step of
        AllSteps
            | Just _ <- input.flags.tester -> [CheckStep, InputsStep, PackageStep, UploadStep]
            | otherwise -> [CheckStep, InputsStep, PackageStep, NotesStep, PushStep, ReleaseStep]
        one -> [one]
    go = \case
        [] -> pure ([], Nothing)
        s : rest ->
            runExceptT (runStep input {step = s}) >>= \case
                Left e -> pure ([], Just e)
                Right printed -> do
                    (more, e) <- go rest
                    pure (printed <> more, e)


runStep :: (Steps es) => PublishInput -> Run es [Styled]
runStep input = case input.step of
    CheckStep -> map plain <$> stepCheck input
    InputsStep -> map plain <$> stepInputs input
    PackageStep -> map plain <$> stepPackage input
    NotesStep -> map plain <$> stepNotes input
    PushStep -> map plain <$> stepPush input
    ReleaseStep -> stepRelease input
    UploadStep -> stepUpload input
    AllSteps -> pure []
