{- | @larp-tools release create|update|verify@ on the host's fork.
@create@ and @update@ need the token; @verify@ runs without the write
effect, so it cannot write.
-}
module Console.LarpTools.Command.Release
    ( run
    ) where

import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Foldable (for_, toList)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommandOnce, usageError)
import Console.LarpTools.Setup (HostRun (..), forHost, loadReleaseSpec)
import Console.LarpTools.Stack (clientFor, hostToken, runForge)
import LarpTools.Cli.Types (Common, ReleaseAction (..), ReleaseOptions (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Config.Token (describeTokenError)
import LarpTools.Forge.Effect.ReleaseWrites (runReleaseWritesHttp)
import LarpTools.Forge.Types (HostId (..), renderRepoRef)
import LarpTools.Release.Publish
    ( CreateInput (..)
    , UpdateInput (..)
    , Wanted (..)
    , describeReleaseError
    , releaseCreate
    , releaseExitCode
    , releaseUpdate
    , releaseVerify
    , renderReleaseOutcome
    )
import LarpTools.Release.Spec (ReleaseSpec (..))


-- | Run a @release@ command on the selected host's fork.
run :: Common -> ReleaseAction -> ReleaseOptions -> IO ()
run common action options = do
    setting <- forHost common
    let host = setting.host
        fork = host.repos.fork
        name = case action of
            CreateAction _ -> "create"
            UpdateAction {} -> "update"
            VerifyAction -> "verify"
        prefix = "release " <> name <> ": "
    for_ options.forkGuard $ \wanted ->
        when (wanted /= fork) $
            usageError $
                prefix <> "host " <> host.hostId.unHostId <> "'s fork is " <> renderRepoRef fork <> ", not " <> renderRepoRef wanted
    body <-
        try (BS.readFile options.bodyFile) >>= \case
            Left (e :: IOException) -> usageError $ prefix <> T.pack (show e)
            Right raw -> either (const $ usageError $ prefix <> "the body file is not UTF-8") pure $ TE.decodeUtf8' raw
    found <- hostToken host
    token <- case (found, action) of
        (Right (t, _), _) -> pure $ Just t
        (Left _, VerifyAction) -> pure Nothing
        (Left errs, _) -> usageError $ prefix <> "no token: " <> T.intercalate "; " (map describeTokenError $ toList errs)
    client <- clientFor host token
    let wanted =
            Wanted
                { fork
                , author = host.gitUser
                , tag = options.tag
                , title = options.title
                , body
                , zipFile = options.zipFile
                , commit = options.commit
                }
        forge = runForge setting.verbosity host client
    result <- case action of
        CreateAction branch -> forge $ runReleaseWritesHttp client $ releaseCreate CreateInput {wanted, branch}
        UpdateAction branch repoDir expectedId -> do
            spec <- loadReleaseSpec prefix
            forge $
                runReleaseWritesHttp client $
                    releaseUpdate UpdateInput {wanted, branch, repoDir, inputsDir = spec.inputsDir, expectedId}
        VerifyAction -> forge $ releaseVerify wanted
    case result of
        Left failure -> failCommandOnce ("release " <> name) (describeReleaseError fork options.tag failure) (releaseExitCode failure)
        Right outcome -> T.putStrLn $ renderReleaseOutcome host.baseUrl fork outcome
