{- | Pull requests as the tool sees them: closed types decoded from the
forge's JSON by "LarpTools.Forge.Wire", with impossible combinations of
the wire's fields (open and merged, say) refused at decoding.
-}
module LarpTools.Forge.Pull
    ( PullRequest (..)
    , PrState (..)
    , Head (..)
    , BranchHead (..)
    , PullFilter (..)
    , PullQuery (..)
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
    , author :: Login
    , state :: PrState
    , head :: Head
    , baseRef :: BranchName
    , locked :: Bool
    , mergeable :: Bool
    -- ^ The forge's last read; a conflict is two false reads in a row.
    , requestedReviewers :: [Login]
    , labels :: [LabelName]
    }
    deriving stock (Eq, Show)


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
    }
    deriving stock (Eq, Show)
