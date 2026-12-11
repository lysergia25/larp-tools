{- | @larp-tools pr open@: open a pull request from a branch of the host's
fork into its upstream.
-}
module Console.LarpTools.Command.PullOpen
    ( run
    ) where

import Data.Foldable (toList)

import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand)
import Console.LarpTools.Setup (HostRun (..), forHost, requireInput, requireTerms)
import Console.LarpTools.Stack (runForge, writeClient)
import LarpTools.Cli.Types (Common, PullOpenOptions (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Effect.PullWrites (runPullWritesHttp, runPullWritesRefused)
import LarpTools.Input (InputFile (..), readInputText)
import LarpTools.Pull.Open (OpenInput (..), describePullError, openPull, pullExitCode, renderOutcome)


-- | Run @pr open@ on the selected host.
run :: Common -> PullOpenOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    terms <- toList <$> requireTerms "pr open" setting.config
    body <- requireInput "pr open" $ readInputText InputFile {what = "the body file", flag = "--body", path = options.bodyFile}
    client <- writeClient "pr open" options.dryRun host
    let input =
            OpenInput
                { forge = host.forge
                , upstream = host.repos.upstream
                , fork = host.repos.fork
                , headBranch = options.headBranch
                , commit = options.commit
                , base = options.base
                , title = options.title
                , body
                , draft = options.draft
                , terms
                , dryRun = options.dryRun
                }
        writes = if options.dryRun then runPullWritesRefused else runPullWritesHttp client
    result <- runForge setting.verbosity host client $ writes $ openPull input
    case result of
        Left failure -> failCommand "pr open" (describePullError failure) (pullExitCode failure)
        Right outcome -> T.putStr $ renderOutcome outcome
