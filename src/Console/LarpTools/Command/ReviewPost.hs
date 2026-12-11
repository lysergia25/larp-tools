{- | @larp-tools review post@: read the body and comments files, then post
the review on the host's upstream. A dry run gets a write interpreter
that sends nothing.
-}
module Console.LarpTools.Command.ReviewPost
    ( run
    ) where

import Data.Bifunctor (bimap)
import Data.Foldable (toList)
import System.Directory (getModificationTime)

import Data.ByteString.Lazy qualified as LBS
import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand, usageError)
import Console.LarpTools.Setup (HostRun (..), forHost, requireInput, requireTerms)
import Console.LarpTools.Stack (readClient, runForge)
import LarpTools.Cli.Types (Common, ReviewPostOptions (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Effect.ReviewWrites (runReviewWritesHttp, runReviewWritesRefused)
import LarpTools.Input (InputError (..), InputFile (..), readInputBody, readInputBytes)
import LarpTools.Review.Activity (floorSeconds)
import LarpTools.Review.Comments (parseComments)
import LarpTools.Review.Post (PostInput (..), describePostReviewError, postExitCode, postReview, renderOutcome)
import LarpTools.Review.Privacy (withoutTerm)


-- | Run @review post@ on the selected host's upstream.
run :: Common -> ReviewPostOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    configured <- requireTerms "review post" setting.config
    terms <-
        either (usageError . ("review post: " <>)) pure $
            maybe Right withoutTerm options.allow $
                toList configured
    body <- requireInput "review post" $ readInputBody InputFile {what = "the body file", flag = "BODY", path = options.bodyFile}
    written <- floorSeconds <$> getModificationTime options.bodyFile
    comments <- case options.commentsFile of
        Nothing -> pure []
        Just path -> do
            let file = InputFile {what = "the comments file", flag = "COMMENTS", path}
            raw <- requireInput "review post" $ readInputBytes file
            requireInput "review post" $ pure $ bimap (InputInvalid file) toList $ parseComments $ LBS.fromStrict raw
    client <- readClient host
    let input =
            PostInput
                { repo = host.repos.upstream
                , number = options.number
                , event = options.event
                , expectedHead = options.expectedHead
                , body
                , bodyWrittenAt = written
                , comments
                , seenAfter = options.seenAfter
                , terms
                , dryRun = options.dryRun
                }
        writes = if options.dryRun then runReviewWritesRefused else runReviewWritesHttp client
    result <- runForge setting.verbosity host client $ writes $ postReview input
    case result of
        Left failure -> failCommand "review post" (describePostReviewError failure) (postExitCode failure)
        Right outcome -> T.putStr $ renderOutcome host.forge outcome
