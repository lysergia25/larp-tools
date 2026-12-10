{- | Releases and their files. Whether a release is a draft and whether it
is a pre-release are independent on the forge, so they are two closed
types rather than one enum that would drop a combination.
-}
module LarpTools.Forge.Release
    ( Release (..)
    , Publication (..)
    , Channel (..)
    , Asset (..)
    , AssetName (..)
    ) where

import Data.Text (Text)
import Numeric.Natural (Natural)

import LarpTools.Forge.Types (Tag)


-- | One release.
data Release = Release
    { tag :: Tag
    , title :: Text
    , body :: Text
    , publication :: Publication
    , channel :: Channel
    , assets :: [Asset]
    }
    deriving stock (Eq, Show)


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
    { name :: AssetName
    , size :: Natural
    -- ^ In bytes.
    , download :: Text
    -- ^ The public download URL. It redirects to another host, so it is
    -- fetched without the token.
    }
    deriving stock (Eq, Show)


-- | An asset's file name, such as @SHA256SUMS.txt@.
newtype AssetName = AssetName {unAssetName :: Text}
    deriving stock (Eq, Ord, Show)
