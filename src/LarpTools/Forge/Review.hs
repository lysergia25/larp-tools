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
    ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

import LarpTools.Forge.Types
    ( Login
    , Sha
    , TeamName
    )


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
-- one (a removed line).
data PostedLine
    = OnNewLine Natural
    | OnOldLine Natural
    deriving stock (Eq, Show)
