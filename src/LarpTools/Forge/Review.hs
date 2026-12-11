{- | Reviews on a pull request as the tool reads them. Every review state the
forge sends maps to one constructor; a state this module does not know
fails decoding by name rather than being dropped.
-}
module LarpTools.Forge.Review
    ( Review (..)
    , ReviewId (..)
    , ReviewState (..)
    , Reviewer (..)
    , ReviewComment (..)
    , ReviewCommentId (..)
    , PostedLine (..)
    , reviewStateName

      -- * Posting
    , ReviewEvent (..)
    , parseReviewEvent
    , eventState
    , NewReview (..)
    , InlineComment (..)
    ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

import LarpTools.Forge.Types
    ( Login
    , Sha
    , TeamName
    )
import LarpTools.Review.Diff (DiffPosition)


-- | One review, or one review request (state 'ReviewRequested').
data Review = Review
    { reviewId :: ReviewId
    , reviewer :: Reviewer
    , state :: ReviewState
    , commit :: Maybe Sha
    -- ^ The head the review was made on; a bare request has none.
    , stale :: Bool
    -- ^ The head has moved since.
    , dismissed :: Bool
    , submittedAt :: Maybe UTCTime
    , body :: Text
    , codeComments :: Natural
    -- ^ How many comments on diff lines the review holds.
    , url :: Text
    -- ^ The review on the web.
    }
    deriving stock (Eq, Show)


-- | The forge's id for a review, unique per host.
newtype ReviewId = ReviewId {unReviewId :: Natural}
    deriving stock (Eq, Ord, Show)


-- | What a review says, as the forge reports it.
data ReviewState
    = Approved
    | ChangesRequested
    | Commented
    | -- | Started and not yet submitted; only its author sees it.
      PendingReview
    | ReviewRequested
    | -- | An approval or change request since dismissed: GitHub keeps
      -- only that (its @DISMISSED@), not which it was. Forgejo keeps the
      -- state and sets 'dismissed'.
      DismissedVerdict
    deriving stock (Eq, Show, Bounded, Enum)


-- | Who a review is from: a user, or a team a review was requested of.
data Reviewer
    = ByUser Login
    | ByTeam TeamName
    deriving stock (Eq, Show)


-- | A comment on a diff line, as a review holds it.
data ReviewComment = ReviewComment
    { commentId :: ReviewCommentId
    , review :: ReviewId
    , author :: Login
    , body :: Text
    , path :: Text
    , line :: PostedLine
    , extraLines :: Natural
    -- ^ How many lines after 'line' the comment also covers.
    , createdAt :: UTCTime
    , url :: Text
    }
    deriving stock (Eq, Show)


-- | The forge's id for a diff-line comment, unique per host.
newtype ReviewCommentId = ReviewCommentId {unReviewCommentId :: Natural}
    deriving stock (Eq, Ord, Show)


-- | Where a diff-line comment sits: a line of the new file, or of the old
-- one (a removed line), or (on GitHub) the whole file, or a line the
-- forge's reply does not name (GitHub's schema makes @line@ and
-- @original_line@ optional).
data PostedLine
    = OnNewLine Natural
    | OnOldLine Natural
    | OnFile
    | OnUnknownLine
    deriving stock (Eq, Show)


-- | A review state as people quote it (GitHub's names, which the scripts
-- that read the tool's lines know).
reviewStateName :: ReviewState -> Text
reviewStateName = \case
    Approved -> "APPROVED"
    ChangesRequested -> "CHANGES_REQUESTED"
    Commented -> "COMMENTED"
    PendingReview -> "PENDING"
    ReviewRequested -> "REVIEW_REQUESTED"
    DismissedVerdict -> "DISMISSED"


-- | What a posted review says.
data ReviewEvent
    = Approve
    | RequestChanges
    | Comment
    deriving stock (Eq, Show, Bounded, Enum)


-- | An event as @review post@ takes it: @APPROVE@, @REQUEST_CHANGES@ or
-- @COMMENT@.
parseReviewEvent :: Text -> Either Text ReviewEvent
parseReviewEvent = \case
    "APPROVE" -> Right Approve
    "REQUEST_CHANGES" -> Right RequestChanges
    "COMMENT" -> Right Comment
    other -> Left $ "the event is APPROVE, REQUEST_CHANGES or COMMENT, not " <> other


-- | The state a review submitted with the event has.
eventState :: ReviewEvent -> ReviewState
eventState = \case
    Approve -> Approved
    RequestChanges -> ChangesRequested
    Comment -> Commented


-- | A review to create, pending until it is submitted.
data NewReview = NewReview
    { commit :: Sha
    -- ^ The head the review and its comments' positions were checked at.
    , body :: Text
    , comments :: [InlineComment]
    }
    deriving stock (Eq, Show)


-- | A comment on a diff position.
data InlineComment = InlineComment
    { at :: DiffPosition
    , body :: Text
    }
    deriving stock (Eq, Show)
