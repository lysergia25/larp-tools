{- | @larp-tools comment@: add a plain comment to an issue's or a pull
request's conversation on the host's upstream, only when it is safe to,
and prove it landed as written.

Before any request the body passes the privacy scan and has one line per
paragraph. Then the thread must not be locked, and nobody else may have
commented or reviewed since the body file was written (unless
@--seen-after@ covers it), as for @review post@. The comment is posted,
then read back by its id and compared.

The decisions are pure ('checkBody', 'planComment', 'compareComment');
'postComment' gathers, decides, then carries out.
-}
module LarpTools.Comment
    ( -- * Input and outcome
      CommentInput (..)
    , CommentOutcome (..)
    , CommentPlan (..)
    , postComment
    , renderCommentOutcome

      -- * Decisions
    , checkBody
    , CommentFacts (..)
    , planComment
    , CommentMismatch (..)
    , compareComment

      -- * Errors
    , CommentError (..)
    , commentExitCode
    , describeCommentError
    ) where

import Control.Monad (forM, when)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (UTCTime)
import Effectful (Eff, (:>))

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Forge.Effect.CommentWrites (CommentWrites, createComment)
import LarpTools.Forge.Effect.Issues (Issues, getIssueComment, getThread, listIssueComments)
import LarpTools.Forge.Effect.Reviews (Reviews, listReviewComments, listReviews)
import LarpTools.Forge.Effect.Server (Server, getCurrentUser)
import LarpTools.Forge.Error (ApiFailure, describeApiFailure)
import LarpTools.Forge.Issue (CommentId (..), IssueComment (..), Thread (..), ThreadKind (..))
import LarpTools.Forge.Review (Review, ReviewComment)
import LarpTools.Forge.Types (ForgeNumber (..), Login (..), RepoRef, renderRepoRef)
import LarpTools.Forge.Wire (encodeNewComment)
import LarpTools.Forge.WriteFailure (WriteFailure, classifyWrite, describeWriteFailure, writeExitCode)
import LarpTools.Review.Activity (ActivityItem, activityItems, describeActivity, reviewsToRead, unreadActivity)
import LarpTools.Review.Post (normalizeBody)
import LarpTools.Review.Privacy (PrivacyHit, Term, describeHit, scan)
import LarpTools.Review.Wrap (WrappedLine, describeWrapped, wrappedLines)


-- | What to post, and the checks' settings.
data CommentInput = CommentInput
    { repo :: RepoRef
    , number :: ForgeNumber
    , body :: Text
    , bodyWrittenAt :: UTCTime
    -- ^ Activity by others from here on must have been read.
    , seenAfter :: Maybe UTCTime
    -- ^ The poster has read everything up to here.
    , terms :: [Term]
    , dryRun :: Bool
    -- ^ Check everything, then show what would be sent instead of sending.
    }
    deriving stock (Eq, Show)


-- | How a run ended without an error.
data CommentOutcome
    = -- | Posted and read back as written.
      CommentPosted IssueComment
    | -- | @--dry-run@: every check passed; this is what would be sent.
      WouldComment CommentPlan
    deriving stock (Eq, Show)


-- | The comment to post.
data CommentPlan = CommentPlan
    { repo :: RepoRef
    , number :: ForgeNumber
    , body :: Text
    , author :: Login
    -- ^ Who the token is: the comment must read back as theirs.
    }
    deriving stock (Eq, Show)


-- | Run the checks, then post (or, on a dry run, stop before posting).
postComment
    :: (Issues :> es, Reviews :> es, Server :> es, CommentWrites :> es)
    => CommentInput
    -> Eff es (Either CommentError CommentOutcome)
postComment input = runExceptT $ do
    except $ checkBody input.terms input.body
    thread <- gather ThreadUnreadable $ getThread input.repo input.number
    me <- gather ActivityUnreadable getCurrentUser
    comments <- gather ActivityUnreadable $ listIssueComments input.repo input.number
    (reviews, lineComments) <- case thread.kind of
        IssueThread -> pure ([], [])
        PullThread -> do
            reviews <- gather ActivityUnreadable $ listReviews input.repo input.number
            lines' <- forM (reviewsToRead me reviews) $ \r ->
                gather ActivityUnreadable $ listReviewComments input.repo input.number r
            pure (reviews, concat lines')
    plan <- except $ planComment input CommentFacts {thread, me, comments, reviews, lineComments}
    if input.dryRun
        then pure $ WouldComment plan
        else do
            posted <- ExceptT $ either (Left . WriteFailed . classifyWrite) Right <$> createComment plan.repo plan.number plan.body
            stored <-
                ExceptT $
                    either (Left . ReadBackUnreadable posted.commentId) Right
                        <$> getIssueComment plan.repo posted.commentId
            case compareComment plan stored of
                [] -> pure $ CommentPosted stored
                ms -> except $ Left $ ReadBackMismatch posted.commentId ms


-- | A read before the write; its failure stops the run.
gather :: (ApiFailure -> CommentError) -> Eff es (Either ApiFailure a) -> ExceptT CommentError (Eff es) a
gather wrap call = ExceptT $ either (Left . wrap) Right <$> call


-- | Before any request: one line per paragraph, and no privacy term.
checkBody :: [Term] -> Text -> Either CommentError ()
checkBody terms body = do
    mapM_ (Left . WrappedBody) $ NE.nonEmpty $ wrappedLines body
    mapM_ (Left . PrivacyHits) $ NE.nonEmpty $ scan terms body []


-- | What 'planComment' decides from.
data CommentFacts = CommentFacts
    { thread :: Thread
    , me :: Login
    , comments :: [IssueComment]
    , reviews :: [Review]
    -- ^ A pull request's; none for an issue.
    , lineComments :: [ReviewComment]
    -- ^ Of the reviews 'reviewsToRead' named.
    }
    deriving stock (Eq, Show)


-- | The comment to post, or why not: the thread is not locked (the forge
-- lets only writers comment then), and nobody else posted since the body
-- was written unless @--seen-after@ covers it.
planComment :: CommentInput -> CommentFacts -> Either CommentError CommentPlan
planComment input facts = do
    when facts.thread.locked $ Left ThreadLocked
    mapM_ (Left . NewerActivity) $
        unreadActivity facts.me input.bodyWrittenAt input.seenAfter $
            activityItems facts.comments facts.reviews facts.lineComments
    Right CommentPlan {repo = input.repo, number = input.number, body = input.body, author = facts.me}


-- | How a read-back differs.
data CommentMismatch
    = AuthorDiffers Login
    | BodyDiffers Text
    deriving stock (Eq, Show)


-- | The stored comment is ours and holds the body ('normalizeBody' on
-- both sides).
compareComment :: CommentPlan -> IssueComment -> [CommentMismatch]
compareComment plan stored =
    [AuthorDiffers stored.author | stored.author /= plan.author]
        <> [BodyDiffers stored.body | normalizeBody stored.body /= normalizeBody plan.body]


-- | Why nothing was posted, or why what was posted needs a person.
data CommentError
    = WrappedBody (NonEmpty WrappedLine)
    | PrivacyHits (NonEmpty PrivacyHit)
    | ThreadUnreadable ApiFailure
    | ThreadLocked
    | ActivityUnreadable ApiFailure
    | NewerActivity (NonEmpty ActivityItem)
    | WriteFailed WriteFailure
    | ReadBackUnreadable CommentId ApiFailure
    | ReadBackMismatch CommentId [CommentMismatch]
    deriving stock (Eq, Show)


-- | 1 the thread could not be read, 2 a wrapped body, 3 refused (locked,
-- or the forge refused; nothing posted), 4 privacy, 5 posted (or maybe)
-- and not as written: check by hand, 7 newer activity or activity that
-- could not be read (as @review post@).
commentExitCode :: CommentError -> Int
commentExitCode = \case
    WrappedBody _ -> 2
    PrivacyHits _ -> 4
    ThreadUnreadable _ -> 1
    ThreadLocked -> 3
    ActivityUnreadable _ -> 7
    NewerActivity _ -> 7
    WriteFailed failure -> writeExitCode failure
    ReadBackUnreadable _ _ -> 5
    ReadBackMismatch _ _ -> 5


-- | Lines for a person.
describeCommentError :: CommentError -> Text
describeCommentError = \case
    WrappedBody ws -> T.unlines $ describeWrapped (toList ws) <> ["not posting"]
    PrivacyHits hits -> T.unlines $ "privacy scan hit in the body; not posting:" : map describeHit (toList hits)
    ThreadUnreadable failure -> "could not read the thread; not posting: " <> describeApiFailure failure
    ThreadLocked -> "the thread is locked; not posting"
    ActivityUnreadable failure -> "could not read the thread's comments and reviews; not posting: " <> describeApiFailure failure
    NewerActivity items -> T.unlines $ describeActivity "posting" items
    WriteFailed failure -> describeWriteFailure failure
    ReadBackUnreadable cid failure ->
        "ERROR: comment " <> idText cid <> " IS POSTED but could not be read back: " <> describeApiFailure failure
    ReadBackMismatch cid ms ->
        T.unlines $
            ("ERROR: comment " <> idText cid <> " IS POSTED but differs from what was planned; fix it by hand:")
                : [ case m of
                        AuthorDiffers who -> "  its author is " <> who.unLogin
                        BodyDiffers b -> "  its body differs; first line: " <> T.takeWhile (/= '\n') (normalizeBody b)
                  | m <- ms
                  ]
  where
    idText cid = T.pack $ show cid.unCommentId


-- | A posted comment as @COMMENT ID URL@; a dry run as the request it
-- would send.
renderCommentOutcome :: CommentOutcome -> Text
renderCommentOutcome = \case
    CommentPosted c -> "COMMENT " <> T.pack (show c.commentId.unCommentId) <> " " <> c.url <> "\n"
    WouldComment plan ->
        T.unlines
            [ "dry run: every check passed; nothing was sent. It would send:"
            , "POST /repos/" <> renderRepoRef plan.repo <> "/issues/" <> T.pack (show plan.number.unForgeNumber) <> "/comments"
            , TE.decodeUtf8With TE.lenientDecode $ LBS.toStrict $ Aeson.encode $ encodeNewComment plan.body
            ]
