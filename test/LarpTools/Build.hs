{- | Small builders for the values tests put in worlds: pull requests,
threads, reviews, timeline entries, comments, commit ids and times. Each
takes only what tests vary and fills the rest with plain defaults.
-}
module LarpTools.Build
    ( upstream
    , utc
    , minutes
    , fullSha
    , pull
    , thread
    , reviewBy
    , entry
    , lineComment
    , issueComment
    ) where

import Data.Text (Text)
import Data.Time (UTCTime (..), addUTCTime, fromGregorian)
import Numeric.Natural (Natural)

import Data.Text qualified as T

import LarpTools.Forge.Issue (CommentId (..), IssueComment (..), Thread (..), ThreadKind (..), ThreadState (..))
import LarpTools.Forge.Pull (BranchHead (..), Head (..), MergeState (..), PrState (..), PullRequest (..))
import LarpTools.Forge.Review
    ( PostedLine
    , Review (..)
    , ReviewComment (..)
    , ReviewCommentId (..)
    , ReviewId (..)
    , ReviewState
    , Reviewer (..)
    )
import LarpTools.Forge.Timeline (TimelineEntry (..), TimelineEvent, TimelineId (..))
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , Login (..)
    , Owner (..)
    , RepoName (..)
    , RepoRef (..)
    , Sha
    , mkSha
    )


-- | The repository tests use as upstream.
upstream :: RepoRef
upstream = RepoRef (Owner "upstream") (RepoName "game")


-- | 2026-12-08, at hours:minutes UTC.
utc :: Int -> Int -> UTCTime
utc hours mins = UTCTime (fromGregorian 2026 12 8) (fromIntegral $ hours * 3600 + mins * 60)


-- | A time moved on by some minutes.
minutes :: Int -> UTCTime -> UTCTime
minutes m = addUTCTime (fromIntegral m * 60)


-- | A full commit id from an 8-digit prefix, padded with zeros and a final
-- digit.
fullSha :: Text -> Sha
fullSha prefix = either (error . T.unpack) id $ mkSha $ T.justifyLeft 39 '0' prefix <> "1"


-- | A pull request by an author at a head, from a branch, into main.
pull :: Natural -> Text -> PrState -> Sha -> Bool -> PullRequest
pull n author state headSha mergeable =
    PullRequest
        { number = ForgeNumber n
        , title = "Pull request " <> T.pack (show n)
        , body = "A description."
        , author = Login author
        , state
        , draft = False
        , head = FromBranch BranchHead {repo = upstream, branch = BranchName "topic", sha = headSha}
        , headLabel = ""
        , baseRef = BranchName "main"
        , locked = False
        , mergeable = if mergeable then MergesCleanly else HasConflicts
        , requestedReviewers = []
        , labels = []
        , url = "https://forge.test/pulls/" <> T.pack (show n)
        }


-- | A thread updated at a time.
thread :: Natural -> Text -> ThreadKind -> ThreadState -> UTCTime -> Thread
thread n author kind state updatedAt = Thread {number = ForgeNumber n, author = Login author, kind, state, locked = False, updatedAt}


-- | A submitted review by a user on a commit.
reviewBy :: Natural -> Text -> ReviewState -> Maybe Sha -> UTCTime -> Review
reviewBy i who state commit submitted =
    Review
        { reviewId = ReviewId i
        , reviewer = ByUser $ Login who
        , state
        , commit
        , stale = False
        , dismissed = False
        , submittedAt = Just submitted
        , body = "review " <> T.pack (show i)
        , codeComments = 0
        , url = "https://forge.test/r/" <> T.pack (show i)
        }


-- | A timeline entry by someone.
entry :: Natural -> Maybe Text -> UTCTime -> TimelineEvent -> TimelineEntry
entry i who when event =
    TimelineEntry
        { entryId = TimelineId i
        , actor = Login <$> who
        , at = when
        , url = "https://forge.test/t/" <> T.pack (show i)
        , event
        }


-- | A diff-line comment in a review.
lineComment :: Natural -> Natural -> Text -> Text -> PostedLine -> Natural -> Text -> UTCTime -> ReviewComment
lineComment i reviewId who path line extraLines body createdAt =
    ReviewComment
        { commentId = ReviewCommentId i
        , review = ReviewId reviewId
        , author = Login who
        , body
        , path
        , line
        , extraLines
        , createdAt
        , url = "https://forge.test/c/" <> T.pack (show i)
        }


-- | A conversation comment.
issueComment :: Natural -> Text -> Text -> UTCTime -> IssueComment
issueComment i who body createdAt =
    IssueComment
        { commentId = CommentId i
        , author = Login who
        , body
        , createdAt
        , url = "https://forge.test/ic/" <> T.pack (show i)
        }
