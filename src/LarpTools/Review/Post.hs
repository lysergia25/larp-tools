{- | @larp-tools review post@: post a review only when it is safe to, and
prove it landed as written. Before any request, the body and comments
pass the privacy scan. Then the pull request must be open, unlocked and
at the head the reviewer read; each inline comment must sit on a line of
the diff at that head; nobody else may have commented or reviewed since
the body file was written (unless @--seen-after@ covers it); and we may
not have a pending review there already. The review is created pending
(only we see it), read back and compared, submitted with its event once
the head is checked again, and read back again.

Every decision is a pure function over gathered facts ('checkPull',
'planReview', 'stillAt', 'compareReadBack', 'compareSubmitted');
'postReview' only gathers and carries out.
-}
module LarpTools.Review.Post
    ( -- * Input and outcome
      PostInput (..)
    , PostOutcome (..)
    , Plan (..)
    , postReview

      -- * Decisions
    , Facts (..)
    , ActivityItem (..)
    , checkPull
    , planReview
    , newerActivity
    , activityItems
    , reviewsToRead
    , stillAt
    , compareReadBack
    , compareSubmitted
    , normalizeBody
    , usableBody

      -- * Errors
    , PostReviewError (..)
    , Stage (..)
    , Mismatch (..)
    , postExitCode
    , describePostReviewError

      -- * Output
    , renderOutcome
    ) where

import Control.Monad (forM, when)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Foldable (toList)
import Data.List (delete, sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import Effectful (Eff, (:>))

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Forge.Effect.Issues (Issues, listIssueComments)
import LarpTools.Forge.Effect.Pulls (Pulls, getDiff, getPull)
import LarpTools.Forge.Effect.ReviewWrites (ReviewWrites, createPendingReview, submitReview)
import LarpTools.Forge.Effect.Reviews (Reviews, getReview, listReviewComments, listReviews)
import LarpTools.Forge.Effect.Server (Server, getCurrentUser)
import LarpTools.Forge.Error (ApiFailure, describeApiFailure)
import LarpTools.Forge.Issue (IssueComment (..))
import LarpTools.Forge.Pull (BranchHead (..), Head (..), PrState (..), PullRequest (..))
import LarpTools.Forge.Review
    ( InlineComment (..)
    , NewReview (..)
    , PostedLine (..)
    , Review (..)
    , ReviewComment (..)
    , ReviewEvent (..)
    , ReviewId (..)
    , ReviewState (..)
    , Reviewer (..)
    , eventState
    , reviewStateName
    )
import LarpTools.Forge.Types
    ( ForgeNumber (..)
    , Login (..)
    , RepoRef
    , Sha
    , ShaPrefix
    , renderRepoRef
    , renderSha
    , renderShaPrefix
    , renderTimestamp
    , shaHasPrefix
    )
import LarpTools.Forge.Wire (encodeNewReview, encodeSubmission)
import LarpTools.Review.Comments (DraftComment (..), commentLabel)
import LarpTools.Review.Diff
    ( DiffParseError
    , NotInDiff
    , Side (..)
    , describeDiffParseError
    , describeNotInDiff
    , locate
    , parsePrDiff
    , positionExtraLines
    , positionHead
    , positionLine
    , positionPath
    , positionSide
    )
import LarpTools.Review.Privacy (PrivacyHit, Term, describeHit, scan)


-- | What to post, and the checks' settings.
data PostInput = PostInput
    { repo :: RepoRef
    , number :: ForgeNumber
    , event :: ReviewEvent
    , expectedHead :: ShaPrefix
    -- ^ The head the reviewer read; the pull request must still be there.
    , body :: Text
    , bodyWrittenAt :: UTCTime
    -- ^ Activity by others from here on must have been read.
    , comments :: [DraftComment]
    , seenAfter :: Maybe UTCTime
    -- ^ The reviewer has read everything up to here.
    , terms :: [Term]
    , dryRun :: Bool
    -- ^ Check everything, then show what would be sent instead of sending.
    }
    deriving stock (Eq, Show)


-- | How a run ended without an error.
data PostOutcome
    = -- | Posted and read back as written.
      Posted Review
    | -- | @--dry-run@: every check passed; this is what would be sent.
      WouldPost Plan
    deriving stock (Eq, Show)


-- | The review to send: created pending with the planned content, then
-- submitted with the event.
data Plan = Plan
    { repo :: RepoRef
    , number :: ForgeNumber
    , event :: ReviewEvent
    , review :: NewReview
    , labels :: [Text]
    -- ^ How messages name each planned comment, in order.
    }
    deriving stock (Eq, Show)


-- | Run the checks, then post (or, on a dry run, stop before posting).
postReview
    :: (Pulls :> es, Reviews :> es, Issues :> es, Server :> es, ReviewWrites :> es)
    => PostInput
    -> Eff es (Either PostReviewError PostOutcome)
postReview input = runExceptT $ do
    except $ privacyCheck input
    pull <- gather PrUnreadable $ getPull input.repo input.number
    except $ checkPull input pull
    me <- gather ActivityUnreadable getCurrentUser
    diff <-
        if null input.comments
            then pure Nothing
            else Just <$> gather DiffUnreadable (getDiff input.repo input.number)
    issueComments <- gather ActivityUnreadable $ listIssueComments input.repo input.number
    reviews <- gather ActivityUnreadable $ listReviews input.repo input.number
    lineComments <- forM (reviewsToRead me reviews) $ \r ->
        gather ActivityUnreadable $ listReviewComments input.repo input.number r
    plan <- except $ planReview input Facts {pull, me, diff, issueComments, reviews, lineComments = concat lineComments}
    if input.dryRun
        then pure $ WouldPost plan
        else do
            gather PrUnreadable (getPull input.repo input.number) >>= except . stillAt Nothing plan
            created <- gather PostFailed $ createPendingReview plan.repo plan.number plan.review
            let rid = created.reviewId
            pending <- gather (ReadBackUnreadable rid WhilePending) $ getReview plan.repo plan.number rid
            posted <- gather (ReadBackUnreadable rid WhilePending) $ listReviewComments plan.repo plan.number rid
            mismatched rid WhilePending $ compareReadBack plan pending posted
            gather (ReadBackUnreadable rid WhilePending) (getPull plan.repo plan.number)
                >>= except . stillAt (Just rid) plan
            _ <- gather (SubmitFailed rid) $ submitReview plan.repo plan.number rid plan.event plan.review.body
            submitted <- gather (ReadBackUnreadable rid AfterSubmit) $ getReview plan.repo plan.number rid
            mismatched rid AfterSubmit $ compareSubmitted plan submitted
            pure $ Posted submitted
  where
    mismatched rid stage = \case
        [] -> pure ()
        ms -> except $ Left $ ReadBackMismatch rid stage ms


-- | A forge call whose failure is the given error.
gather :: (ApiFailure -> PostReviewError) -> Eff es (Either ApiFailure a) -> ExceptT PostReviewError (Eff es) a
gather wrap call = ExceptT $ either (Left . wrap) Right <$> call


-- | The scan, before anything leaves the machine.
privacyCheck :: PostInput -> Either PostReviewError ()
privacyCheck input = maybe (Right ()) (Left . PrivacyHits) $ NE.nonEmpty $ scan input.terms input.body input.comments


-- | The pull request is open, unlocked and at the head the reviewer read.
checkPull :: PostInput -> PullRequest -> Either PostReviewError ()
checkPull input pull
    | pull.state /= Open = Left $ PrNotOpen pull.state
    | pull.locked = Left PrLocked
    | not (shaHasPrefix input.expectedHead current) = Left $ HeadMoved input.expectedHead current
    | otherwise = Right ()
  where
    current = headSha pull


-- | The commit a pull request's head is at.
headSha :: PullRequest -> Sha
headSha pull = case pull.head of
    FromBranch b -> b.sha
    FrozenImport sha -> sha
    HeadRepoGone _ sha -> sha


-- | What 'planReview' decides from.
data Facts = Facts
    { pull :: PullRequest
    , me :: Login
    , diff :: Maybe Text
    -- ^ Read only when there are inline comments.
    , issueComments :: [IssueComment]
    , reviews :: [Review]
    , lineComments :: [ReviewComment]
    -- ^ Of the reviews 'reviewsToRead' named.
    }


-- | Others' reviews with diff-line comments: their comments are activity
-- too.
reviewsToRead :: Login -> [Review] -> [ReviewId]
reviewsToRead me reviews = [r.reviewId | r <- reviews, r.reviewer /= ByUser me, r.codeComments > 0]


-- | The review to post, or why not, checked in this order: an approval or
-- change request on our own pull request (the forge refuses it); each
-- comment's place in the diff; a pending review of ours already there
-- (the forge would add to it); others' activity since the body file.
planReview :: PostInput -> Facts -> Either PostReviewError Plan
planReview input facts = do
    when (facts.pull.author == facts.me && input.event /= Comment) $
        Left $
            CannotJudgeOwnPull input.event
    placed <- case (input.comments, facts.diff) of
        ([], _) -> Right []
        (_, Nothing) -> Left $ DiffUnreadableAt current
        (drafts, Just text) -> do
            diff <- either (Left . DiffUnparsable) Right $ parsePrDiff current text
            let located = [(d, locate diff d.target) | d <- drafts]
            case NE.nonEmpty [(d, why) | (d, Left why) <- located] of
                Just missing -> Left $ NotInDiff missing
                Nothing -> Right [(d, pos) | (d, Right pos) <- located]
    case [r.reviewId | r <- facts.reviews, r.reviewer == ByUser facts.me, r.state == PendingReview] of
        rid : _ -> Left $ PendingReviewExists rid
        [] -> Right ()
    newerActivity facts.me input.bodyWrittenAt input.seenAfter $
        activityItems facts.issueComments facts.reviews facts.lineComments
    Right
        Plan
            { repo = input.repo
            , number = input.number
            , event = input.event
            , review =
                NewReview
                    { commit = current
                    , body = input.body
                    , comments = [InlineComment {at = pos, body = d.body} | (d, pos) <- placed]
                    }
            , labels = map (commentLabel . fst) placed
            }
  where
    current = headSha facts.pull


-- | A comment, review or diff-line comment by someone.
data ActivityItem = ActivityItem
    { author :: Login
    , at :: UTCTime
    , text :: Text
    , url :: Text
    }
    deriving stock (Eq, Show)


-- | Every submitted item, oldest first. Pending reviews and review
-- requests are not activity.
activityItems :: [IssueComment] -> [Review] -> [ReviewComment] -> [ActivityItem]
activityItems comments reviews lineComments =
    sortOn (.at) $
        [ActivityItem c.author c.createdAt c.body c.url | c <- comments]
            <> [ ActivityItem who t r.body r.url
               | r <- reviews
               , r.state `elem` [Approved, ChangesRequested, Commented]
               , ByUser who <- [r.reviewer]
               , Just t <- [r.submittedAt]
               ]
            <> [ActivityItem c.author c.createdAt c.body c.url | c <- lineComments]


-- | Others' items at or after the time the body was written must all be
-- at or before @--seen-after@.
newerActivity :: Login -> UTCTime -> Maybe UTCTime -> [ActivityItem] -> Either PostReviewError ()
newerActivity me written seen items = case NE.nonEmpty [i | i <- items, i.author /= me, i.at >= written] of
    Nothing -> Right ()
    Just new
        | Just s <- seen, maximum (fmap (.at) new) <= s -> Right ()
        | otherwise -> Left $ NewerActivity new


-- | Right before a write: the pull request is still open, unlocked and at
-- the head the plan was checked at (and its positions with it). With a
-- review id, a pending review of ours is already there.
stillAt :: Maybe ReviewId -> Plan -> PullRequest -> Either PostReviewError ()
stillAt pending plan pull
    | pull.state == Open
    , not pull.locked
    , headSha pull == plan.review.commit
    , all ((== plan.review.commit) . positionHead . (.at)) plan.review.comments =
        Right ()
    | otherwise = Left $ ChangedBeforeWrite pending plan.review.commit pull.state (headSha pull)


-- | How a read-back differs from the plan.
data Mismatch
    = StateDiffers ReviewState
    | BodyDiffers Text
    | CommitDiffers (Maybe Sha)
    | CommentMissing Text
    | CommentCount Int Int
    deriving stock (Eq, Show)


-- | The pending review as planned: pending, the body, the commit, and each
-- comment's path, line, side, extra lines and body, in any order.
compareReadBack :: Plan -> Review -> [ReviewComment] -> [Mismatch]
compareReadBack plan review posted =
    [StateDiffers review.state | review.state /= PendingReview]
        <> bodyMismatch plan review
        <> [CommitDiffers review.commit | review.commit /= Just plan.review.commit]
        <> missing (zip plan.labels plan.review.comments) (map postedKey posted)
        <> [CommentCount (length plan.review.comments) (length posted) | length posted /= length plan.review.comments]
  where
    missing [] _ = []
    missing ((label, c) : rest) keys
        | plannedKey c `elem` keys = missing rest (delete (plannedKey c) keys)
        | otherwise = CommentMissing label : missing rest keys
    plannedKey c =
        ( positionPath c.at
        , case positionSide c.at of
            NewSide -> OnNewLine $ positionLine c.at
            OldSide -> OnOldLine $ positionLine c.at
        , positionExtraLines c.at
        , normalizeBody c.body
        )
    postedKey c = (c.path, c.line, c.extraLines, normalizeBody c.body)


-- | The submitted review: the event's state and the body.
compareSubmitted :: Plan -> Review -> [Mismatch]
compareSubmitted plan review =
    [StateDiffers review.state | review.state /= eventState plan.event] <> bodyMismatch plan review


bodyMismatch :: Plan -> Review -> [Mismatch]
bodyMismatch plan review = [BodyDiffers review.body | normalizeBody review.body /= normalizeBody plan.review.body]


-- | A body file's text, if it has something to post.
usableBody :: Text -> Maybe Text
usableBody text
    | T.null (T.strip text) = Nothing
    | otherwise = Just text


-- | Text as compared after a round trip: no carriage returns, no trailing
-- spaces on a line, no blank lines at either end.
normalizeBody :: Text -> Text
normalizeBody =
    T.intercalate "\n"
        . dropEndWhile T.null
        . dropWhile T.null
        . map T.stripEnd
        . T.splitOn "\n"
        . T.replace "\r" ""
  where
    dropEndWhile p = reverse . dropWhile p . reverse


-- | Why nothing was posted, or why what was posted needs a person.
data PostReviewError
    = PrivacyHits (NonEmpty PrivacyHit)
    | PrUnreadable ApiFailure
    | PrNotOpen PrState
    | PrLocked
    | HeadMoved ShaPrefix Sha
    | CannotJudgeOwnPull ReviewEvent
    | DiffUnreadable ApiFailure
    | -- | The diff was not read though there are comments (a bug trap).
      DiffUnreadableAt Sha
    | DiffUnparsable DiffParseError
    | NotInDiff (NonEmpty (DraftComment, NotInDiff))
    | PendingReviewExists ReviewId
    | ActivityUnreadable ApiFailure
    | NewerActivity (NonEmpty ActivityItem)
    | -- | The pull request changed before a write: the pending review left
      -- behind, if any; the planned head; the state and head now.
      ChangedBeforeWrite (Maybe ReviewId) Sha PrState Sha
    | -- | The create failed; whether anything was created is unknown.
      PostFailed ApiFailure
    | ReadBackUnreadable ReviewId Stage ApiFailure
    | ReadBackMismatch ReviewId Stage [Mismatch]
    | SubmitFailed ReviewId ApiFailure
    deriving stock (Eq, Show)


-- | Whether a review was still pending (only we see it) or submitted.
data Stage
    = WhilePending
    | AfterSubmit
    deriving stock (Eq, Show, Bounded, Enum)


-- | post-review.sh's exit codes: 2 usage, 3 the pull request is closed,
-- locked or moved (nothing public posted), 4 privacy, 5 posted or maybe
-- posted and wrong (fix by hand), 6 a comment is not in the diff, 7 newer
-- activity or activity that could not be read.
postExitCode :: PostReviewError -> Int
postExitCode = \case
    PrivacyHits _ -> 4
    PrUnreadable _ -> 3
    PrNotOpen _ -> 3
    PrLocked -> 3
    HeadMoved _ _ -> 3
    CannotJudgeOwnPull _ -> 2
    DiffUnreadable _ -> 6
    DiffUnreadableAt _ -> 6
    DiffUnparsable _ -> 6
    NotInDiff _ -> 6
    PendingReviewExists _ -> 3
    ActivityUnreadable _ -> 7
    NewerActivity _ -> 7
    ChangedBeforeWrite {} -> 3
    PostFailed _ -> 5
    ReadBackUnreadable {} -> 5
    ReadBackMismatch {} -> 5
    SubmitFailed _ _ -> 5


-- | Lines for a person.
describePostReviewError :: PostReviewError -> Text
describePostReviewError = \case
    PrivacyHits hits ->
        T.unlines $ "privacy scan hit in the body or comments; not posting:" : map describeHit (toList hits)
    PrUnreadable failure -> "could not read the pull request; not posting: " <> describeApiFailure failure
    PrNotOpen state -> "the pull request is " <> stateName state <> "; not posting"
    PrLocked -> "the pull request is locked; not posting"
    HeadMoved expected actual ->
        "the pull request's head is "
            <> renderSha actual
            <> ", not "
            <> renderShaPrefix expected
            <> "...; it moved; not posting"
    CannotJudgeOwnPull event ->
        "the forge refuses "
            <> eventName event
            <> " on our own pull request; post COMMENT instead; not posting"
    DiffUnreadable failure -> "could not read the pull request's diff; not posting: " <> describeApiFailure failure
    DiffUnreadableAt sha -> "the diff at " <> renderSha sha <> " was not read; not posting"
    DiffUnparsable why -> "the pull request's diff does not parse (" <> describeDiffParseError why <> "); not posting"
    NotInDiff missing ->
        T.unlines $
            [commentLabel d <> ": " <> describeNotInDiff why | (d, why) <- toList missing]
                <> ["not posting"]
    PendingReviewExists rid ->
        "we have a pending review ("
            <> reviewIdText rid
            <> ") on this pull request; the forge would add this one to it."
            <> " Submit or delete it on the forge first; not posting"
    ActivityUnreadable failure ->
        "could not read the pull request's comments and reviews; not posting: " <> describeApiFailure failure
    NewerActivity items ->
        T.unlines $
            ( tshow (length items)
                <> " comment(s) or review(s) by others since the body file was written;"
                <> " read them, then rerun with --seen-after <time of the newest>; not posting:"
            )
                : concat
                    [ ["  " <> i.author.unLogin <> " " <> renderTimestamp i.at <> " " <> i.url, "    " <> excerpt i.text]
                    | i <- toList items
                    ]
    ChangedBeforeWrite pending planned state now ->
        "the pull request changed before posting (it is "
            <> stateName state
            <> " at "
            <> renderSha now
            <> ", checked at "
            <> renderSha planned
            <> ")"
            <> maybe
                "; not posting"
                (\rid -> "; pending review " <> reviewIdText rid <> " is left unsubmitted (only we see it): delete it on the forge")
                pending
    PostFailed failure ->
        "ERROR: creating the review failed; check the pull request by hand: " <> describeApiFailure failure
    ReadBackUnreadable rid stage failure ->
        "ERROR: review " <> reviewIdText rid <> " " <> stageText stage <> " but could not be read back: " <> describeApiFailure failure
    ReadBackMismatch rid stage ms ->
        T.unlines $
            ("ERROR: review " <> reviewIdText rid <> " " <> stageText stage <> " but differs from what was planned; fix it by hand:")
                : map mismatch ms
    SubmitFailed rid failure ->
        "ERROR: pending review "
            <> reviewIdText rid
            <> " could not be submitted (only we see it); submit or delete it by hand: "
            <> describeApiFailure failure
  where
    eventName = \case
        Approve -> "an approval"
        RequestChanges -> "a change request"
        Comment -> "a comment"
    stateName = \case
        Open -> "open"
        Closed -> "closed"
        Merged -> "merged"
    stageText = \case
        WhilePending -> "is pending (only we see it)"
        AfterSubmit -> "IS POSTED"
    mismatch = \case
        StateDiffers state -> "  its state is " <> reviewStateName state
        BodyDiffers posted -> "  its body differs; posted first line: " <> firstLine posted
        CommitDiffers commit -> "  its commit is " <> maybe "none" renderSha commit
        CommentMissing label -> "  " <> label <> ": no posted comment has this path, line, side and body"
        CommentCount want got -> "  " <> tshow want <> " comments planned, " <> tshow got <> " posted"
    firstLine = fromMaybe "" . listToMaybe . T.lines . normalizeBody
    excerpt t =
        let one = T.unwords $ T.words t
         in if T.length one > 200 then T.take 200 one <> "..." else one
    reviewIdText rid = tshow rid.unReviewId


-- | A posted review as @STATE URL@; a dry run as the requests it would
-- send.
renderOutcome :: PostOutcome -> Text
renderOutcome = \case
    Posted review -> reviewStateName review.state <> " " <> review.url <> "\n"
    WouldPost plan ->
        T.unlines
            [ "dry run: every check passed; nothing was sent. It would send:"
            , "POST /repos/" <> renderRepoRef plan.repo <> "/pulls/" <> number plan <> "/reviews"
            , json $ encodeNewReview plan.review
            , "POST /repos/" <> renderRepoRef plan.repo <> "/pulls/" <> number plan <> "/reviews/<the new review's id>"
            , json $ encodeSubmission plan.event plan.review.body
            ]
  where
    number plan = tshow plan.number.unForgeNumber
    json = TE.decodeUtf8With TE.lenientDecode . LBS.toStrict . Aeson.encode


tshow :: (Show a) => a -> Text
tshow = T.pack . show
