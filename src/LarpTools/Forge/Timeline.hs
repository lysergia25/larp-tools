{- | A thread's timeline: its comments, reviews, pushes and state changes in
order, each with who did it. Every entry type the forge sends maps to one
constructor; the ones the tool acts on carry their data, the rest are a
closed list ('OtherKind'), and a type the list lacks fails decoding by
name rather than being dropped.
-}
module LarpTools.Forge.Timeline
    ( TimelineEntry (..)
    , TimelineId (..)
    , TimelineEvent (..)
    , Push (..)
    , OtherKind (..)
    , otherKindName
    ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

import LarpTools.Forge.Review (ReviewId)
import LarpTools.Forge.Types (Login, Sha)


-- | One entry.
data TimelineEntry = TimelineEntry
    { entryId :: TimelineId
    , actor :: Maybe Login
    -- ^ Who did it; the forge leaves it out when it cannot say.
    , at :: UTCTime
    , url :: Text
    -- ^ The entry on the web; empty for some kinds.
    , event :: TimelineEvent
    }
    deriving stock (Eq, Show)


-- | The forge's id for a timeline entry, unique per host.
newtype TimelineId = TimelineId {unTimelineId :: Natural}
    deriving stock (Eq, Ord, Show)


-- | What happened.
data TimelineEvent
    = -- | A comment, with its text.
      CommentAdded Text
    | -- | A review was submitted; its state is in the reviews listing.
      ReviewSubmitted ReviewId
    | -- | Commits were pushed to a pull request's head.
      HeadPushed Push
    | StateClosed
    | StateReopened
    | -- | The pull request was merged (no separate close entry follows).
      StateMerged
    | OtherEvent OtherKind
    deriving stock (Eq, Show)


-- | A push to a pull request's head.
data Push = Push
    { forced :: Bool
    , commits :: [Sha]
    -- ^ The pushed commits; for a force push, the old head and the new.
    }
    deriving stock (Eq, Show)


-- | The entry types the tool lists but does not act on (Forgejo's
-- @commentStrings@, less the ones 'TimelineEvent' names).
data OtherKind
    = IssueRef
    | CommitRef
    | CommentRef
    | PullRef
    | LabelChange
    | MilestoneChange
    | AssigneesChange
    | TitleChange
    | BranchDeleted
    | TrackingStarted
    | TrackingStopped
    | TimeAdded
    | TrackingCancelled
    | DeadlineAdded
    | DeadlineModified
    | DeadlineRemoved
    | DependencyAdded
    | DependencyRemoved
    | CodeComment
    | Locked
    | Unlocked
    | TargetBranchChange
    | TimeDeleted
    | ReviewRequest
    | ProjectChange
    | ProjectColumnChange
    | ReviewDismissed
    | IssueRefChange
    | MergeScheduled
    | MergeUnscheduled
    | Pinned
    | Unpinned
    | ActionAggregate
    deriving stock (Eq, Show, Bounded, Enum)


-- | The forge's @type@ value for each kind.
otherKindName :: OtherKind -> Text
otherKindName = \case
    IssueRef -> "issue_ref"
    CommitRef -> "commit_ref"
    CommentRef -> "comment_ref"
    PullRef -> "pull_ref"
    LabelChange -> "label"
    MilestoneChange -> "milestone"
    AssigneesChange -> "assignees"
    TitleChange -> "change_title"
    BranchDeleted -> "delete_branch"
    TrackingStarted -> "start_tracking"
    TrackingStopped -> "stop_tracking"
    TimeAdded -> "add_time_manual"
    TrackingCancelled -> "cancel_tracking"
    DeadlineAdded -> "added_deadline"
    DeadlineModified -> "modified_deadline"
    DeadlineRemoved -> "removed_deadline"
    DependencyAdded -> "add_dependency"
    DependencyRemoved -> "remove_dependency"
    CodeComment -> "code"
    Locked -> "lock"
    Unlocked -> "unlock"
    TargetBranchChange -> "change_target_branch"
    TimeDeleted -> "delete_time_manual"
    ReviewRequest -> "review_request"
    ProjectChange -> "project"
    ProjectColumnChange -> "project_board"
    ReviewDismissed -> "dismiss_review"
    IssueRefChange -> "change_issue_ref"
    MergeScheduled -> "pull_scheduled_merge"
    MergeUnscheduled -> "pull_cancel_scheduled_merge"
    Pinned -> "pin"
    Unpinned -> "unpin"
    ActionAggregate -> "action_aggregator"
