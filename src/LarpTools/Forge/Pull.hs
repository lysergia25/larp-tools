{- | Pull requests as the tool sees them: closed types decoded from the
forge's JSON by "LarpTools.Forge.Wire", with impossible combinations of
the wire's fields (open and merged, say) refused at decoding.
-}
module LarpTools.Forge.Pull
    ( PullRequest (..)
    , PrState (..)
    , MergeState (..)
    , Head (..)
    , BranchHead (..)
    , PullFilter (..)
    , PullQuery (..)
    , NewPull (..)
    ) where

import Data.Text (Text)

import LarpTools.Forge.Types
    ( BranchName
    , ForgeNumber
    , LabelName
    , Login
    , RepoRef
    , Sha
    )


-- | One pull request.
data PullRequest = PullRequest
    { number :: ForgeNumber
    , title :: Text
    , body :: Text
    , author :: Login
    , state :: PrState
    , draft :: Bool
    -- ^ The forge's reading of the title: it starts with one of the
    -- instance's work-in-progress prefixes ("LarpTools.Pull.Draft").
    , head :: Head
    , headLabel :: Text
    -- ^ The forge's label for the head, as it sends it (empty when it
    -- sends none). A mirror's import names its GitHub number there
    -- (@github-bot/gh-<N>@).
    , baseRef :: BranchName
    , locked :: Bool
    , mergeable :: MergeState
    -- ^ The forge's last read; a conflict is two conflicting reads in a
    -- row.
    , requestedReviewers :: [Login]
    , labels :: [LabelName]
    , url :: Text
    -- ^ The pull request on the web.
    }
    deriving stock (Eq, Show)


-- | Whether a pull request merges into its base, as the forge last
-- worked it out.
data MergeState
    = MergesCleanly
    | HasConflicts
    | -- | Not worked out yet: GitHub answers @null@ while it computes, and
      -- its listings do not say.
      MergeNotComputed
    deriving stock (Eq, Show, Bounded, Enum)


-- | Whether a pull request is open, closed unmerged, or merged.
data PrState
    = Open
    | Closed
    | Merged
    deriving stock (Eq, Show, Bounded, Enum)


-- | Where a pull request's commits come from.
data Head
    = -- | A branch in a repository that still exists.
      FromBranch BranchHead
    | -- | A pull request imported from GitHub: its head is
      -- @refs/pull/N/head@ in the base repository, with no branch behind it,
      -- so new commits need a new pull request.
      FrozenImport Sha
    | -- | A branch whose repository was deleted; only the commit is known.
      HeadRepoGone BranchName Sha
    deriving stock (Eq, Show)


-- | A head branch and the commit it pointed at when read.
data BranchHead = BranchHead
    { repo :: RepoRef
    , branch :: BranchName
    , sha :: Sha
    }
    deriving stock (Eq, Show)


-- | Which pull requests a listing returns.
data PullFilter
    = OnlyOpen
    | OnlyClosed
    | AnyState
    deriving stock (Eq, Show, Bounded, Enum)


-- | A listing's filters.
data PullQuery = PullQuery
    { state :: PullFilter
    , poster :: Maybe Login
    -- ^ Only pull requests this user opened.
    , headBranch :: Maybe BranchName
    -- ^ Only pull requests whose head branch has this name, in any
    -- repository: the forge filters by name alone.
    }
    deriving stock (Eq, Show)


-- | A pull request to open from a branch of the host's fork into its
-- upstream, as a draft or not. GitHub takes a draft flag; Forgejo has
-- none, and its interpreter sends a draft as a title with a
-- work-in-progress prefix ("LarpTools.Pull.Draft").
data NewPull = NewPull
    { headOwner :: Login
    -- ^ The fork's owner: the forge finds that user's fork of the base
    -- repository.
    , headBranch :: BranchName
    , base :: BranchName
    , title :: Text
    -- ^ Without a draft prefix.
    , body :: Text
    , draft :: Bool
    }
    deriving stock (Eq, Show)
