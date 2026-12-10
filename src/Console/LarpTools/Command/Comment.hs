{- | @larp-tools comment@: comment on an issue or pull request on the
host's upstream.
-}
module Console.LarpTools.Command.Comment
    ( run
    ) where

import Data.Foldable (toList)
import System.Directory (getModificationTime)

import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand)
import Console.LarpTools.Setup (HostRun (..), forHost, requireInput, requireTerms)
import Console.LarpTools.Stack (runForge, writeClient)
import LarpTools.Cli.Types (CommentOptions (..), Common)
import LarpTools.Comment (CommentInput (..), commentExitCode, describeCommentError, postComment, renderCommentOutcome)
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Effect.CommentWrites (runCommentWritesHttp, runCommentWritesRefused)
import LarpTools.Input (InputFile (..), readInputBody)
import LarpTools.Review.Activity (floorSeconds)


-- | Run @comment@ on the selected host.
run :: Common -> CommentOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    terms <- toList <$> requireTerms "comment" setting.config
    body <- requireInput "comment" $ readInputBody InputFile {what = "the body file", flag = "--body", path = options.bodyFile}
    written <- floorSeconds <$> getModificationTime options.bodyFile
    client <- writeClient "comment" options.dryRun host
    let input =
            CommentInput
                { repo = host.repos.upstream
                , number = options.number
                , body
                , bodyWrittenAt = written
                , seenAfter = options.seenAfter
                , terms
                , dryRun = options.dryRun
                }
        writes = if options.dryRun then runCommentWritesRefused else runCommentWritesHttp client
    result <- runForge setting.verbosity host client $ writes $ postComment input
    case result of
        Left failure -> failCommand "comment" (describeCommentError failure) (commentExitCode failure)
        Right outcome -> T.putStr $ renderCommentOutcome outcome
