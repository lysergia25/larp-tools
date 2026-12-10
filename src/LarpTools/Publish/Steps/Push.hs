-- | @publish push@: the snapshot branch to the fork's remote.
module LarpTools.Publish.Steps.Push
    ( stepPush
    , pushCommandLine
    ) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (throwE)
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Forge.Effect.Refs (getBranchCommit)
import LarpTools.Forge.Error (describeApiFailure)
import LarpTools.Forge.Types (BranchName (..), HostId (..), Sha, renderRepoRef, renderSha)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.Internal (Run, Steps, git, gitWrite, loadState)
import LarpTools.Publish.Internal.Snapshot (snapshotAbsent, snapshotUnmoved)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.PlayList (Names (..))
import LarpTools.Publish.State (Inputs (..), State (..), shellQuote, stateNames)
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Repo (Push (..), pushBranch, remoteUrl)


-- | @push@: the snapshot branch to the fork's remote, read back.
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
