{- | @larp-tools review post@: read the body and comments files, then post
the review on the host's upstream. A dry run gets a write interpreter
that sends nothing.
-}
module Console.LarpTools.Command.ReviewPost
    ( run
    ) where

import Control.Exception (IOException, try)
import Data.Foldable (toList)
import System.Directory (getModificationTime)

import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand, usageError)
import Console.LarpTools.Setup (HostRun (..), forHost, requireTerms)
import Console.LarpTools.Stack (readClient, runForge)
import LarpTools.Body (usableBody)
import LarpTools.Cli.Types (Common, ReviewPostOptions (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Effect.ReviewWrites (runReviewWritesHttp, runReviewWritesRefused)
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
    body <-
        try (T.readFile options.bodyFile) >>= \case
            Right text -> maybe (usageError $ "review post: the body file is empty: " <> T.pack options.bodyFile) pure $ usableBody text
            Left (e :: IOException) -> usageError $ "review post: " <> T.pack (show e)
    written <- floorSeconds <$> getModificationTime options.bodyFile
    comments <- case options.commentsFile of
        Nothing -> pure []
        Just file ->
            try (LBS.readFile file) >>= \case
                Left (e :: IOException) -> usageError $ "review post: bad comments file: " <> T.pack (show e)
                Right raw -> either (usageError . ("review post: bad comments file: " <>)) (pure . toList) $ parseComments raw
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
        Right outcome -> T.putStr $ renderOutcome outcome
