{- | The two kinds of zip an official Linux release ships, as the command
line and output name them.
-}
module LarpTools.Release.AssetKind
    ( AssetKind (..)
    , parseAssetKind
    , renderAssetKind
    ) where

import Data.Text (Text)


-- | The two kinds of zip a Linux release ships.
data AssetKind
    = -- | The whole package, for a new install.
      FullZip
    | -- | What changed, extracted over an install.
      UpdateZip
    deriving stock (Eq, Ord, Show, Bounded, Enum)


-- | @full@ or @update@.
parseAssetKind :: Text -> Either Text AssetKind
parseAssetKind = \case
    "full" -> Right FullZip
    "update" -> Right UpdateZip
    other -> Left $ "full or update, not " <> other


-- | @full@ or @update@, as the command line and output spell them.
renderAssetKind :: AssetKind -> Text
renderAssetKind = \case
    FullZip -> "full"
    UpdateZip -> "update"
