{- | @larp-tools review request@: ask users to review a pull request on the
host's upstream.
-}
module Console.LarpTools.Command.ReviewRequest
    ( run
    ) where

import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand)
import Console.LarpTools.Setup (HostRun (..), forHost)
import Console.LarpTools.Stack (runForge, writeClient)
import LarpTools.Cli.Types (Common, ReviewRequestOptions (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Effect.ReviewerWrites (runReviewerWritesHttp, runReviewerWritesRefused)
import LarpTools.Review.Request (RequestInput (..), describeRequestError, renderRequestOutcome, requestExitCode, requestReview)


-- | Run @review request@ on the selected host.
run :: Common -> ReviewRequestOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    client <- writeClient "review request" options.dryRun host
    let input =
            RequestInput
                { forge = host.forge
                , repo = host.repos.upstream
                , number = options.number
                , users = options.users
                , dismissedByPush = options.dismissedByPush
                , dryRun = options.dryRun
                }
        writes = if options.dryRun then runReviewerWritesRefused else runReviewerWritesHttp client
    result <- runForge setting.verbosity host client $ writes $ requestReview input
    case result of
        Left failure -> failCommand "review request" (describeRequestError failure) (requestExitCode failure)
        Right outcome -> T.putStr $ renderRequestOutcome outcome
