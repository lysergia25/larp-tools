{- | @larp-tools review request@: ask users to review a pull request on the
host's upstream, never voiding a live approval.

Asking a user again clears the "official" mark of their earlier reviews
(Forgejo's @AddReviewRequest@, @models/issues/review.go@), so asking a
user whose approval still stands would undo it. Hence the rule
('requestVerdict'): a user's latest verdict (their newest approval,
change request or request, as the forge picks it in
@GetReviewByIssueIDAndUserID@) must not be a live approval (not stale,
not dismissed). With @--dismissed-by-push@ (re-asking those our push
dismissed) it must be an approval or change request that is stale or
dismissed. The pull request must be open, and its author is never asked
(the forge refuses).

The read-back reads the pull request's @requested_reviewers@ and the
reviews. On Forgejo the first alone cannot fail for a user who approved:
the forge lists there everyone whose latest verdict stands, approvals
included (@LoadRequestedReviewers@, @models/issues/pull.go@), so each
user's latest verdict must also be a request. GitHub keeps requests out
of the reviews and lists in @requested_reviewers@ only those still asked
("Once a requested reviewer submits a review, they are no longer
considered a requested reviewer", "REST API endpoints for review
requests"), so there being listed is the read-back. GitHub's dismissed
review keeps no verdict ('DismissedVerdict'); it counts as a dismissed
approval or change request. The live-approval rule stays on GitHub too:
whether a request there voids an approval is not documented, and not
asking keeps the approval either way.
-}
module LarpTools.Review.Request
    ( -- * Input and outcome
      RequestInput (..)
    , RequestOutcome (..)
    , RequestPlan (..)
    , requestReview
    , renderRequestOutcome

      -- * Decisions
    , latestVerdict
    , Refusal (..)
    , requestVerdict
    , planRequest
    , RequestMismatch (..)
    , compareRequested

      -- * Errors
    , RequestError (..)
    , requestExitCode
    , describeRequestError
    ) where

import Control.Monad (unless)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (listToMaybe)
import Data.Ord (Down (..))
import Data.Text (Text)
import Effectful (Eff, (:>))

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Forge.Effect.Pulls (Pulls, getPull)
import LarpTools.Forge.Effect.ReviewerWrites (ReviewerWrites, requestReviewers)
import LarpTools.Forge.Effect.Reviews (Reviews, listReviews)
import LarpTools.Forge.Error (ApiFailure, describeApiFailure)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Pull (PrState (..), PullRequest (..))
import LarpTools.Forge.Review (Review (..), ReviewId (..), ReviewState (..), Reviewer (..), reviewStateName)
import LarpTools.Forge.Types (ForgeNumber (..), Login (..), RepoRef, renderRepoRef)
import LarpTools.Forge.Wire (encodeReviewRequest)
import LarpTools.Forge.WriteFailure (WriteFailure, classifyWrite, describeWriteFailure, writeExitCode)


-- | Whom to ask, and the checks' settings.
data RequestInput = RequestInput
    { forge :: ForgeKind
    -- ^ How the read-back finds the requests.
    , repo :: RepoRef
    , number :: ForgeNumber
    , users :: NonEmpty Login
    , dismissedByPush :: Bool
    -- ^ Each user's latest verdict must be one our push made stale or
    -- dismissed.
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | How a run ended without an error.
data RequestOutcome
    = -- | Asked, and read back as asked.
      Requested RequestPlan PullRequest
    | -- | @--dry-run@: every check passed; this is what would be sent.
      WouldRequest RequestPlan
    deriving stock (Eq, Show)


-- | The request to send.
data RequestPlan = RequestPlan
    { forge :: ForgeKind
    , repo :: RepoRef
    , number :: ForgeNumber
    , users :: NonEmpty Login
    }
    deriving stock (Eq, Show)


-- | Check, ask, read back.
requestReview
    :: (Pulls :> es, Reviews :> es, ReviewerWrites :> es)
    => RequestInput
    -> Eff es (Either RequestError RequestOutcome)
requestReview input = runExceptT $ do
    pull <- gather $ getPull input.repo input.number
    reviews <- gather $ listReviews input.repo input.number
    plan <- except $ planRequest input pull reviews
    if input.dryRun
        then pure $ WouldRequest plan
        else do
            _ <- ExceptT $ either (Left . WriteFailed . classifyWrite) Right <$> requestReviewers plan.repo plan.number plan.users
            after <- readBack $ getPull plan.repo plan.number
            reviewsAfter <- readBack $ listReviews plan.repo plan.number
            case compareRequested plan after reviewsAfter of
                [] -> pure $ Requested plan after
                ms -> except $ Left $ ReadBackMismatch ms
  where
    gather call = ExceptT $ either (Left . ReadFailed) Right <$> call
    readBack call = ExceptT $ either (Left . ReadBackUnreadable) Right <$> call


-- | A user's latest verdict on the pull request: their review with the
-- highest id among approvals, change requests and review requests,
-- dismissed or not (the forge's @GetReviewByIssueIDAndUserID@).
-- Comments and pending reviews are not verdicts.
latestVerdict :: Login -> [Review] -> Maybe Review
latestVerdict user reviews =
    listToMaybe $
        sortOn
            (Down . (.reviewId))
            [ r
            | r <- reviews
            , r.reviewer == ByUser user
            , r.state `elem` [Approved, ChangesRequested, ReviewRequested, DismissedVerdict]
            ]


-- | Why a user is not asked.
data Refusal
    = -- | The user's approval stands; asking again would void it.
      LiveApproval ReviewId
    | -- | @--dismissed-by-push@, but the latest verdict is not an approval
      -- or change request that is stale or dismissed (if any, its id and
      -- state).
      NotDismissedByPush (Maybe (ReviewId, ReviewState))
    | -- | The pull request's author: the forge does not let them review.
      IsAuthor
    deriving stock (Eq, Show)


-- | Whether a user may be asked, from their latest verdict.
requestVerdict :: Bool -> Maybe Review -> Either Refusal ()
requestVerdict dismissedByPush latest
    | dismissedByPush = case latest of
        Just r
            | r.state `elem` [Approved, ChangesRequested, DismissedVerdict]
            , r.stale || r.dismissed ->
                Right ()
        other -> Left $ NotDismissedByPush $ fmap (\r -> (r.reviewId, r.state)) other
    | Just r <- latest
    , r.state == Approved
    , not r.stale
    , not r.dismissed =
        Left $ LiveApproval r.reviewId
    | otherwise = Right ()


-- | The request, or every reason not to: the pull request is open, and
-- each user may be asked.
planRequest :: RequestInput -> PullRequest -> [Review] -> Either RequestError RequestPlan
planRequest input pull reviews = do
    unless (pull.state == Open) $ Left $ NotOpen pull.state
    case NE.nonEmpty [(user, why) | user <- toList input.users, Left why <- [refusal user]] of
        Just refused -> Left $ Refused refused
        Nothing -> Right RequestPlan {forge = input.forge, repo = input.repo, number = input.number, users = input.users}
  where
    refusal user
        | user == pull.author = Left IsAuthor
        | otherwise = requestVerdict input.dismissedByPush $ latestVerdict user reviews


-- | How a read-back differs, per user.
data RequestMismatch
    = -- | Not in the pull request's @requested_reviewers@.
      NotListed Login
    | -- | The latest verdict is not a request (its state, if any).
      NotRequested Login (Maybe ReviewState)
    deriving stock (Eq, Show)


-- | Each user is listed as a requested reviewer and, on Forgejo, their
-- latest verdict is a request.
compareRequested :: RequestPlan -> PullRequest -> [Review] -> [RequestMismatch]
compareRequested plan pull reviews = concatMap check $ toList plan.users
  where
    check user =
        [NotListed user | user `notElem` pull.requestedReviewers]
            <> case plan.forge of
                GitHub -> []
                Forgejo -> case (.state) <$> latestVerdict user reviews of
                    Just ReviewRequested -> []
                    other -> [NotRequested user other]


-- | Why nothing was asked, or why what was asked needs a person.
data RequestError
    = ReadFailed ApiFailure
    | NotOpen PrState
    | Refused (NonEmpty (Login, Refusal))
    | WriteFailed WriteFailure
    | ReadBackUnreadable ApiFailure
    | ReadBackMismatch [RequestMismatch]
    deriving stock (Eq, Show)


-- | 1 a read failed (nothing sent), 3 refused (by a rule or by the forge:
-- nothing sent; 403 is "not permitted for this account"), 5 sent (or
-- maybe) and not as asked: check by hand.
requestExitCode :: RequestError -> Int
requestExitCode = \case
    ReadFailed _ -> 1
    NotOpen _ -> 3
    Refused _ -> 3
    WriteFailed failure -> writeExitCode failure
    ReadBackUnreadable _ -> 5
    ReadBackMismatch _ -> 5


-- | Lines for a person.
describeRequestError :: RequestError -> Text
describeRequestError = \case
    ReadFailed failure -> "a read failed; nothing sent: " <> describeApiFailure failure
    NotOpen state -> "the pull request is " <> stateName state <> "; nothing sent"
    Refused refused ->
        T.unlines $
            "not asking anyone; nothing sent:" : [user.unLogin <> ": " <> why r | (user, r) <- toList refused]
    WriteFailed failure -> describeWriteFailure failure
    ReadBackUnreadable failure -> "ERROR: the request was sent but could not be read back: " <> describeApiFailure failure
    ReadBackMismatch ms ->
        T.unlines $
            "ERROR: the request was sent but does not read back as asked; check by hand:"
                : [ case m of
                        NotListed user -> "  " <> user.unLogin <> " is not among the requested reviewers"
                        NotRequested user state ->
                            "  " <> user.unLogin <> "'s latest verdict is " <> maybe "none" reviewStateName state
                  | m <- ms
                  ]
  where
    stateName = \case
        Open -> "open"
        Closed -> "closed"
        Merged -> "merged"
    why = \case
        LiveApproval rid ->
            "their approval (review " <> idText rid <> ") stands; asking again would void it. Re-ask only those our push dismissed"
        NotDismissedByPush Nothing -> "--dismissed-by-push, but they have no approval or change request"
        NotDismissedByPush (Just (rid, state)) ->
            "--dismissed-by-push, but their latest verdict (review "
                <> idText rid
                <> ", "
                <> reviewStateName state
                <> ") is neither stale nor dismissed"
        IsAuthor -> "the pull request's author cannot review it"
    idText rid = T.pack $ show rid.unReviewId


-- | Asked as @REQUESTED LOGIN... URL@; a dry run as the request it would
-- send.
renderRequestOutcome :: RequestOutcome -> Text
renderRequestOutcome = \case
    Requested plan pull -> T.unwords ("REQUESTED" : map (.unLogin) (toList plan.users) <> [pull.url]) <> "\n"
    WouldRequest plan ->
        T.unlines
            [ "dry run: every check passed; nothing was sent. It would send:"
            , "POST /repos/" <> renderRepoRef plan.repo <> "/pulls/" <> T.pack (show plan.number.unForgeNumber) <> "/requested_reviewers"
            , TE.decodeUtf8With TE.lenientDecode $ LBS.toStrict $ Aeson.encode $ encodeReviewRequest $ toList plan.users
            ]
