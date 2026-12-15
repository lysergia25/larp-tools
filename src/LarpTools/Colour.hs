{- | Colour in a report (docs/agents/cli.md, "Colour"): whether a run's
stdout is coloured, and the terminal's own palette for each mark of a
'Styled' report. Colour adds emphasis, never meaning: the words are the
same with it or without.
-}
module LarpTools.Colour
    ( Colouring (..)
    , decideColour
    , PaletteColour (..)
    , paletteColour
    , paletteIndex
    , paint
    ) where

import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Colour.Choice (ColourChoice (..))
import LarpTools.Styled (Emphasis (..), Styled, pieces, plainText)


-- | Whether a run's report is coloured.
data Colouring
    = Coloured
    | Uncoloured
    deriving stock (Eq, Show, Bounded, Enum)


-- | The decision, from @--color@, the value of @NO_COLOR@ ('Nothing' when
-- unset) and whether stdout is a terminal: @always@ and @never@ win;
-- @auto@ colours a terminal's output unless @NO_COLOR@ is set and not
-- empty.
decideColour :: ColourChoice -> Maybe Text -> Bool -> Colouring
decideColour choice noColour terminal = case choice of
    ColourAlways -> Coloured
    ColourNever -> Uncoloured
    ColourAuto
        | terminal && maybe True T.null noColour -> Coloured
        | otherwise -> Uncoloured


-- | The colours a report uses, of the terminal's 16: by index, never RGB,
-- so the user's theme decides the shades.
data PaletteColour
    = Red
    | Green
    | Yellow
    | Magenta
    deriving stock (Eq, Show, Bounded, Enum)


-- | Red for a failure, yellow for a warning, green for a pass, magenta
-- for the one thing to look at.
paletteColour :: Emphasis -> PaletteColour
paletteColour = \case
    Failure -> Red
    Warning -> Yellow
    Success -> Green
    Focus -> Magenta


-- | The colour's index in the terminal's palette.
paletteIndex :: PaletteColour -> Int
paletteIndex = \case
    Red -> 1
    Green -> 2
    Yellow -> 3
    Magenta -> 5


-- | The report as printed: its words alone, or each marked piece in its
-- colour, the terminal's own foreground restored after it.
paint :: Colouring -> Styled -> Text
paint = \case
    Uncoloured -> plainText
    Coloured -> T.concat . map painted . pieces
  where
    painted = \case
        (Nothing, text) -> text
        (Just emphasis, text) -> foreground (paletteIndex $ paletteColour emphasis) <> text <> defaultForeground
    foreground index = "\ESC[" <> T.pack (show $ 30 + index) <> "m"
    defaultForeground = "\ESC[39m"
