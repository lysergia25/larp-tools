{- | Assertions on a report with colour forced on (docs/agents/cli.md,
"Colour"): the right colour around the right word, and the same text
once the escapes are taken out.
-}
module LarpTools.ColourAssert
    ( assertColoured
    , assertUncoloured
    , assertNoEscape
    , stripEscapes
    , escapeIn
    ) where

import Data.Text (Text)
import GHC.Stack (HasCallStack)
import Test.Tasty.HUnit (assertFailure, (@?=))

import Data.Text qualified as T

import LarpTools.Assert (assertContains)
import LarpTools.Colour (Colouring (..), PaletteColour, paint, paletteIndex)
import LarpTools.Styled (Styled, plainText)


-- | Painted with colour on, the word is in the colour, and taking the
-- escapes out gives exactly the plain report.
assertColoured :: (HasCallStack) => PaletteColour -> Text -> Styled -> IO ()
assertColoured colour word report = do
    let painted = paint Coloured report
    assertContains (escapeIn colour <> word <> "\ESC[39m") painted
    stripEscapes painted @?= plainText report


-- | Painted with colour on, the fragment is there and outside every
-- colour: before each place it is, the last escape is the reset, or
-- there is none.
assertUncoloured :: (HasCallStack) => Text -> Styled -> IO ()
assertUncoloured fragment report = do
    let painted = paint Coloured report
        places = T.breakOnAll fragment painted
        outside (before, _) = case T.breakOnAll "\ESC[" before of
            [] -> True
            escapes -> "\ESC[39m" `T.isPrefixOf` snd (last escapes)
    assertContains fragment painted
    case filter (not . outside) places of
        [] -> pure ()
        (before, _) : _ -> assertFailure $ "expected " <> show fragment <> " uncoloured, but it is coloured after " <> show (T.takeEnd 40 before)


-- | No escape character anywhere.
assertNoEscape :: (HasCallStack) => Text -> IO ()
assertNoEscape text = case T.breakOn "\ESC" text of
    (_, "") -> pure ()
    (before, _) -> assertFailure $ "an escape after " <> show (T.takeEnd 40 before)


-- | The escape that turns a colour on.
escapeIn :: PaletteColour -> Text
escapeIn colour = "\ESC[3" <> T.pack (show $ paletteIndex colour) <> "m"


-- | The text without its colour escapes (@ESC [ digits m@).
stripEscapes :: Text -> Text
stripEscapes text = case T.breakOn "\ESC[" text of
    (before, "") -> before
    (before, rest) ->
        let afterBracket = T.drop 2 rest
            (digits, tailText) = T.span (`elem` ['0' .. '9']) afterBracket
         in case T.uncons tailText of
                Just ('m', more) | not (T.null digits) -> before <> stripEscapes more
                _ -> before <> "\ESC[" <> stripEscapes afterBracket
