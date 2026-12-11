{- | Releases and their files. Whether a release is a draft and whether it
is a pre-release are independent on the forge, so they are two closed
types rather than one enum that would drop a combination. The tool only
ever makes published, stable releases ('NewRelease' has no field for
either flag).
-}
module LarpTools.Forge.Release
    ( Release (..)
    , ReleaseId (..)
    , Publication (..)
    , Channel (..)
    , Asset (..)
    , AssetId (..)
    , AssetName (..)
    , NewRelease (..)
    , ReleaseEdit (..)
    ) where

import Data.Text (Text)
import Numeric.Natural (Natural)

import LarpTools.Forge.Types (BranchName, Login, Tag)


-- | One release.
data Release = Release
    { releaseId :: ReleaseId
    , tag :: Tag
    , target :: Text
    -- ^ What the tag was made from when the forge made it: a branch name
    -- or a commit id, as the creator gave it.
    , title :: Text
    , body :: Text
    , author :: Login
    , publication :: Publication
    , channel :: Channel
    , assets :: [Asset]
    }
    deriving stock (Eq, Show)


-- | A release's number on the forge.
newtype ReleaseId = ReleaseId {unReleaseId :: Natural}
    deriving stock (Eq, Ord, Show)


-- | Whether others can see the release.
data Publication
    = Draft
    | Published
    deriving stock (Eq, Show, Bounded, Enum)


-- | Whether the release is marked as a pre-release.
data Channel
    = PreRelease
    | Stable
    deriving stock (Eq, Show, Bounded, Enum)


-- | A file attached to a release.
data Asset = Asset
    { assetId :: AssetId
    , name :: AssetName
    , size :: Natural
    -- ^ In bytes.
    , download :: Text
    -- ^ The public download URL. It may redirect to another host, so it is
    -- fetched without the token.
    }
    deriving stock (Eq, Show)


-- | An asset's number on the forge.
newtype AssetId = AssetId {unAssetId :: Natural}
    deriving stock (Eq, Ord, Show)


-- | An asset's file name, such as @SHA256SUMS.txt@.
newtype AssetName = AssetName {unAssetName :: Text}
    deriving stock (Eq, Ord, Show)


-- | A release to create: published, its tag made by the forge at the
-- target branch's tip; stable (a release) or a pre-release (a test
-- build).
data NewRelease = NewRelease
    { tag :: Tag
    , target :: BranchName
    , title :: Text
    , body :: Text
    , channel :: Channel
    }
    deriving stock (Eq, Show)


-- | What an update replaces in a release: its title and body. The tag,
-- the flags and the target stay as they are.
data ReleaseEdit = ReleaseEdit
    { title :: Text
    , body :: Text
    }
    deriving stock (Eq, Show)
