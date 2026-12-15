{- | What @--color@ asks for, as the command line names it. Whether a
run's output is coloured is decided from it in "LarpTools.Colour".
-}
module LarpTools.Colour.Choice
    ( ColourChoice (..)
    , parseColourChoice
    , renderColourChoice
    ) where

import Data.Text (Text)


-- | What @--color@ asks for.
data ColourChoice
    = -- | Colour only on a terminal, and not when @NO_COLOR@ is set; the
      -- default.
      ColourAuto
    | -- | Colour wherever stdout goes, @NO_COLOR@ or not.
      ColourAlways
    | -- | No colour.
      ColourNever
    deriving stock (Eq, Show, Bounded, Enum)


-- | @auto@, @always@ or @never@.
parseColourChoice :: Text -> Either Text ColourChoice
parseColourChoice = \case
    "auto" -> Right ColourAuto
    "always" -> Right ColourAlways
    "never" -> Right ColourNever
    other -> Left $ "auto, always or never, not " <> other


-- | @auto@, @always@ or @never@, as the command line spells them.
renderColourChoice :: ColourChoice -> Text
renderColourChoice = \case
    ColourAuto -> "auto"
    ColourAlways -> "always"
    ColourNever -> "never"
