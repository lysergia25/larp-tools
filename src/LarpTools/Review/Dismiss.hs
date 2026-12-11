{- | @larp-tools review dismiss@: dismiss a review on one of our pull
requests on the host's upstream, with a message giving the context, and
prove it is dismissed.

Before any request the message passes the privacy scan and has one line
per paragraph. Then the pull request must be open and ours, and the
review an approval or a change request not yet dismissed: Forgejo
dismisses only those, on open pull requests, and answers 403 otherwise
(@dismissReview@, @routers/api/v1/repo/pull_review.go@), so these are
checked first and a 403 can only mean the account may not (the forge
lets only the repository's admins dismiss). The review is read back:
@dismissed@ must be true.

The decision is pure ('planDismiss'); 'dismiss' gathers, decides, then
carries out.
-}
module LarpTools.Review.Dismiss
    ( -- * Input and outcome
      DismissInput (..)
    , DismissOutcome (..)
    , DismissPlan (..)
    , dismiss
    , renderDismissOutcome

      -- * Decisions
    , checkMessage
    , planDismiss

      -- * Errors
    , DismissError (..)
    , dismissExitCode
    , describeDismissError
    ) where

import Control.Monad (unless, when)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Effectful (Eff, (:>))

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Forge.Effect.Pulls (Pulls, getPull)
import LarpTools.Forge.Effect.ReviewerWrites (ReviewerWrites, dismissReview)
import LarpTools.Forge.Effect.Reviews (Reviews, getReview)
import LarpTools.Forge.Effect.Server (Server, getCurrentUser)
import LarpTools.Forge.Error (ApiFailure, describeApiFailure)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Pull (PrState (..), PullRequest (..))
import LarpTools.Forge.Review (Review (..), ReviewId (..), ReviewState (..), reviewStateName)
import LarpTools.Forge.Types (ForgeNumber (..), Login (..), RepoRef, renderRepoRef)
import LarpTools.Forge.Wire (encodeDismissal)
import LarpTools.Forge.Wire.GitHub qualified as GitHub
import LarpTools.Forge.WriteFailure (WriteFailure, classifyWrite, describeWriteFailure, writeExitCode)
import LarpTools.Review.Privacy (PrivacyHit, Term, describeHit, scan)
import LarpTools.Review.Wrap (WrappedLine, describeWrapped, wrappedLines)


-- | What to dismiss, and the checks' settings.
data DismissInput = DismissInput
    { repo :: RepoRef
    , number :: ForgeNumber
    , review :: ReviewId
    , message :: Text
    , terms :: [Term]
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | How a run ended without an error.
data DismissOutcome
    = -- | Dismissed, and read back so.
      Dismissed Review
    | -- | @--dry-run@: every check passed; this is what would be sent.
      WouldDismiss DismissPlan
    deriving stock (Eq, Show)


-- | The dismissal to send.
data DismissPlan = DismissPlan
    { repo :: RepoRef
    , number :: ForgeNumber
    , review :: ReviewId
    , message :: Text
    }
    deriving stock (Eq, Show)


-- | Check, dismiss, read back.
dismiss
    :: (Pulls :> es, Reviews :> es, Server :> es, ReviewerWrites :> es)
    => DismissInput
    -> Eff es (Either DismissError DismissOutcome)
dismiss input = runExceptT $ do
    except $ checkMessage input.terms input.message
    me <- gather getCurrentUser
    pull <- gather $ getPull input.repo input.number
    review <- gather $ getReview input.repo input.number input.review
    plan <- except $ planDismiss input me pull review
    if input.dryRun
        then pure $ WouldDismiss plan
        else do
            _ <- ExceptT $ either (Left . WriteFailed . classifyWrite) Right <$> dismissReview plan.repo plan.number plan.review plan.message
            after <- ExceptT $ either (Left . ReadBackUnreadable) Right <$> getReview plan.repo plan.number plan.review
            unless after.dismissed $ except $ Left NotDismissedAfter
            pure $ Dismissed after
  where
    gather call = ExceptT $ either (Left . ReadFailed) Right <$> call


-- | Before any request: a message, with one line per paragraph and no
-- privacy term.
checkMessage :: [Term] -> Text -> Either DismissError ()
checkMessage terms message = do
    when (T.null $ T.strip message) $ Left EmptyMessage
    mapM_ (Left . WrappedMessage) $ NE.nonEmpty $ wrappedLines message
    mapM_ (Left . PrivacyHits) $ NE.nonEmpty $ scan terms message []


-- | The dismissal, or why not: the pull request is open and ours; the
-- review an approval or change request not yet dismissed.
planDismiss :: DismissInput -> Login -> PullRequest -> Review -> Either DismissError DismissPlan
planDismiss input me pull review = do
    unless (pull.state == Open) $ Left $ NotOpen pull.state
    unless (pull.author == me) $ Left $ NotOurs pull.author
    when review.dismissed $ Left AlreadyDismissed
    unless (review.state `elem` [Approved, ChangesRequested]) $ Left $ NotAVerdict review.state
    Right DismissPlan {repo = input.repo, number = input.number, review = input.review, message = input.message}


-- | Why nothing was dismissed, or why what was sent needs a person.
data DismissError
    = EmptyMessage
    | WrappedMessage (NonEmpty WrappedLine)
    | PrivacyHits (NonEmpty PrivacyHit)
    | ReadFailed ApiFailure
    | NotOpen PrState
    | NotOurs Login
    | -- | Only approvals and change requests can be dismissed.
      NotAVerdict ReviewState
    | AlreadyDismissed
    | WriteFailed WriteFailure
    | ReadBackUnreadable ApiFailure
    | -- | The forge answered, yet the review is not dismissed.
      NotDismissedAfter
    deriving stock (Eq, Show)


-- | 1 a read failed (nothing sent), 2 a bad message, 3 refused (by a rule
-- or by the forge: nothing sent; 403 is "not permitted for this
-- account"), 4 privacy, 5 sent (or maybe) and not dismissed: check by
-- hand.
dismissExitCode :: DismissError -> Int
dismissExitCode = \case
    EmptyMessage -> 2
    WrappedMessage _ -> 2
    PrivacyHits _ -> 4
    ReadFailed _ -> 1
    NotOpen _ -> 3
    NotOurs _ -> 3
    NotAVerdict _ -> 3
    AlreadyDismissed -> 3
    WriteFailed failure -> writeExitCode failure
    ReadBackUnreadable _ -> 5
    NotDismissedAfter -> 5


-- | Lines for a person.
describeDismissError :: DismissError -> Text
describeDismissError = \case
    EmptyMessage -> "the message is empty: say what the reviewer misread and the evidence; nothing sent"
    WrappedMessage ws -> T.unlines $ describeWrapped (toList ws) <> ["nothing sent"]
    PrivacyHits hits -> T.unlines $ "privacy scan hit in the message; nothing sent:" : map describeHit (toList hits)
    ReadFailed failure -> "a read failed; nothing sent: " <> describeApiFailure failure
    NotOpen state -> "the pull request is " <> stateName state <> "; nothing sent"
    NotOurs author -> "the pull request is " <> author.unLogin <> "'s; we dismiss reviews only on ours; nothing sent"
    NotAVerdict state -> "the review is " <> reviewStateName state <> "; only an approval or a change request can be dismissed; nothing sent"
    AlreadyDismissed -> "the review is already dismissed; nothing sent"
    WriteFailed failure -> describeWriteFailure failure
    ReadBackUnreadable failure -> "ERROR: the dismissal was sent but the review could not be read back: " <> describeApiFailure failure
    NotDismissedAfter -> "ERROR: the dismissal was sent but the review does not read back as dismissed; check by hand"
  where
    stateName = \case
        Open -> "open"
        Closed -> "closed"
        Merged -> "merged"


-- | Dismissed as @DISMISSED ID URL@; a dry run as the request it would
-- send.
renderDismissOutcome :: ForgeKind -> DismissOutcome -> Text
renderDismissOutcome forge = \case
    Dismissed review -> "DISMISSED " <> T.pack (show review.reviewId.unReviewId) <> " " <> review.url <> "\n"
    WouldDismiss plan ->
        T.unlines
            [ "dry run: every check passed; nothing was sent. It would send:"
            , (if forge == GitHub then "PUT" else "POST")
                <> " /repos/"
                <> renderRepoRef plan.repo
                <> "/pulls/"
                <> T.pack (show plan.number.unForgeNumber)
                <> "/reviews/"
                <> T.pack (show plan.review.unReviewId)
                <> "/dismissals"
            , TE.decodeUtf8With TE.lenientDecode $ LBS.toStrict $ Aeson.encode $ case forge of
                Forgejo -> encodeDismissal plan.message
                GitHub -> GitHub.encodeDismissal plan.message
            ]
