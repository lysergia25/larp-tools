{- | @larp-tools pr ready@: turn a draft of ours on the host's upstream
into a ready pull request.
-}
module Console.LarpTools.Command.PullReady
    ( run
    ) where

import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand)
import Console.LarpTools.Setup (HostRun (..), forHost)
import Console.LarpTools.Stack (runForge, writeClient)
import LarpTools.Cli.Types (Common, PullReadyOptions (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Effect.PullWrites (runPullWritesHttp, runPullWritesRefused)
import LarpTools.Pull.Open (ReadyInput (..), describePullError, pullExitCode, readyPull, renderOutcome)


-- | Run @pr ready@ on the selected host.
run :: Common -> PullReadyOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    client <- writeClient "pr ready" options.dryRun host
    let writes = if options.dryRun then runPullWritesRefused else runPullWritesHttp client
    result <-
        runForge setting.verbosity host client $
            writes $
                readyPull ReadyInput {forge = host.forge, upstream = host.repos.upstream, number = options.number, dryRun = options.dryRun}
    case result of
        Left failure -> failCommand "pr ready" (describePullError failure) (pullExitCode failure)
        Right outcome -> T.putStr $ renderOutcome outcome
