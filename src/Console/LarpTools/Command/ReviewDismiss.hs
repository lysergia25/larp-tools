{- | @larp-tools review dismiss@: dismiss a review on one of our pull
requests on the host's upstream.
-}
module Console.LarpTools.Command.ReviewDismiss
    ( run
    ) where

import Data.Foldable (toList)

import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand)
import Console.LarpTools.Setup (HostRun (..), forHost, requireInput, requireTerms)
import Console.LarpTools.Stack (runForge, writeClient)
import LarpTools.Cli.Types (Common, ReviewDismissOptions (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Effect.ReviewerWrites (runReviewerWritesHttp, runReviewerWritesRefused)
import LarpTools.Input (InputFile (..), readInputText)
import LarpTools.Review.Dismiss (DismissInput (..), describeDismissError, dismiss, dismissExitCode, renderDismissOutcome)


-- | Run @review dismiss@ on the selected host.
run :: Common -> ReviewDismissOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    terms <- toList <$> requireTerms "review dismiss" setting.config
    message <- requireInput "review dismiss" $ readInputText InputFile {what = "the message file", flag = "--message", path = options.messageFile}
    client <- writeClient "review dismiss" options.dryRun host
    let input =
            DismissInput
                { repo = host.repos.upstream
                , number = options.number
                , review = options.review
                , message
                , terms
                , dryRun = options.dryRun
                }
        writes = if options.dryRun then runReviewerWritesRefused else runReviewerWritesHttp client
    result <- runForge setting.verbosity host client $ writes $ dismiss input
    case result of
        Left failure -> failCommand "review dismiss" (describeDismissError failure) (dismissExitCode failure)
        Right outcome -> T.putStr $ renderDismissOutcome host.forge outcome
