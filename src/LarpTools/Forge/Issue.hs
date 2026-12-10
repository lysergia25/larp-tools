{- | Issues and pull requests as threads of conversation: what a listing of
recently updated threads says about each, and the comments on one. A pull
request is also an issue on the forge, so these cover both.
-}
module LarpTools.Forge.Issue
    ( Thread (..)
    , ThreadKind (..)
    , ThreadState (..)
    , IssueComment (..)
    , CommentId (..)
    ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

import LarpTools.Forge.Types (ForgeNumber, Login)


-- | One issue or pull request, as a listing shows it.
data Thread = Thread
    { number :: ForgeNumber
    , author :: Login
    , kind :: ThreadKind
    , state :: ThreadState
    , locked :: Bool
    -- ^ Only those who can write to the repository may comment.
    , updatedAt :: UTCTime
    }
    deriving stock (Eq, Show)


-- | Whether a thread is a pull request.
data ThreadKind
    = IssueThread
    | PullThread
    deriving stock (Eq, Show, Bounded, Enum)


-- | Whether a thread is open; a merged pull request is closed.
data ThreadState
    = ThreadOpen
    | ThreadClosed
    deriving stock (Eq, Show, Bounded, Enum)


-- | A comment in a thread's conversation (not one on a diff line).
data IssueComment = IssueComment
    { commentId :: CommentId
    , author :: Login
    , body :: Text
    , createdAt :: UTCTime
    , url :: Text
    -- ^ The comment on the web.
    }
    deriving stock (Eq, Show)


-- | The forge's id for a comment, unique per host.
newtype CommentId = CommentId {unCommentId :: Natural}
    deriving stock (Eq, Ord, Show)
