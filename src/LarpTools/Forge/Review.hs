{- | Reviews on a pull request as the tool reads them. Every review state the
forge sends maps to one constructor; a state this module does not know
fails decoding by name rather than being dropped.
-}
module LarpTools.Forge.Review
    ( Review (..)
    , ReviewId (..)
    , ReviewState (..)
    , Reviewer (..)
    ) where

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
