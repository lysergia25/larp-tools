{- | Colour (docs/agents/cli.md, "Colour"): the decision over @--color@,
@NO_COLOR@ and the terminal, the palette, and painting a 'Styled'
report: the marks become colour and nothing else changes.
-}
module LarpTools.ColourTest (tests) where

import Hedgehog (Gen, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Colour (Colouring (..), PaletteColour (..), decideColour, paint, paletteColour, paletteIndex)
import LarpTools.Colour.Choice (ColourChoice (..), parseColourChoice, renderColourChoice)
import LarpTools.ColourAssert (assertColoured, stripEscapes)
import LarpTools.Styled
    ( Emphasis (..)
    , Styled
    , dropStyled
    , emphasise
    , justifyLeftStyled
    , mapStyled
    , pieces
    , plain
    , plainText
    , stripEndStyled
    , stripStartStyled
    , takeStyled
    , warnLine
    )


tests :: TestTree
tests =
    testGroup
        "Colour"
        [ testCase "the decision: always and never win; auto colours a terminal unless NO_COLOR is set and not empty" $
            [ (choice, noColour, terminal, decideColour choice noColour terminal)
            | choice <- [minBound .. maxBound]
            , noColour <- [Nothing, Just "", Just "1"]
            , terminal <- [True, False]
            ]
                @?= [ (ColourAuto, Nothing, True, Coloured)
                    , (ColourAuto, Nothing, False, Uncoloured)
                    , (ColourAuto, Just "", True, Coloured)
                    , (ColourAuto, Just "", False, Uncoloured)
                    , (ColourAuto, Just "1", True, Uncoloured)
                    , (ColourAuto, Just "1", False, Uncoloured)
                    , (ColourAlways, Nothing, True, Coloured)
                    , (ColourAlways, Nothing, False, Coloured)
                    , (ColourAlways, Just "", True, Coloured)
                    , (ColourAlways, Just "", False, Coloured)
                    , (ColourAlways, Just "1", True, Coloured)
                    , (ColourAlways, Just "1", False, Coloured)
                    , (ColourNever, Nothing, True, Uncoloured)
                    , (ColourNever, Nothing, False, Uncoloured)
                    , (ColourNever, Just "", True, Uncoloured)
                    , (ColourNever, Just "", False, Uncoloured)
                    , (ColourNever, Just "1", True, Uncoloured)
                    , (ColourNever, Just "1", False, Uncoloured)
                    ]
        , testCase "--color: auto, always, never, and nothing else" $ do
            map (parseColourChoice . renderColourChoice) [minBound .. maxBound] @?= map Right [minBound .. maxBound]
            parseColourChoice "sometimes" @?= Left "auto, always or never, not sometimes"
            parseColourChoice "Always" @?= Left "auto, always or never, not Always"
        , testCase "the palette: red FAIL, yellow WARN, green OK, magenta the one thing to look at, by index" $ do
            [(e, paletteColour e) | e <- [minBound .. maxBound]]
                @?= [(Failure, Red), (Warning, Yellow), (Success, Green), (Focus, Magenta)]
            [(c, paletteIndex c) | c <- [minBound .. maxBound]] @?= [(Red, 1), (Green, 2), (Yellow, 3), (Magenta, 5)]
        , testCase "painted with colour on: each mark in its colour, the foreground restored after it" $ do
            paint Coloured ("a " <> emphasise Failure "FAIL" <> " b " <> emphasise Focus "x")
                @?= "a \ESC[31mFAIL\ESC[39m b \ESC[35mx\ESC[39m"
            paint Coloured (emphasise Success "OK" <> emphasise Warning "WARN") @?= "\ESC[32mOK\ESC[39m\ESC[33mWARN\ESC[39m"
            paint Coloured "no marks" @?= "no marks"
        , testCase "painted with colour off: the plain words" $
            paint Uncoloured ("a " <> emphasise Failure "FAIL") @?= "a FAIL"
        , testCase "a warning line: the step, WARN in yellow, the message" $ do
            assertColoured Yellow "WARN" $ warnLine "upload" "close to the quota"
            plainText (warnLine "upload" "close to the quota") @?= "upload: WARN: close to the quota"
            plainText (warnLine "" "close") @?= "WARN: close"
        , testProperty "painted with colour on, then the escapes taken out: exactly the words" $ property $ do
            report <- forAll styled
            stripEscapes (paint Coloured report) === plainText report
            paint Uncoloured report === plainText report
        , testProperty "cutting and padding: the words as Text does it, the marks where they were" $ property $ do
            report <- forAll styled
            n <- forAll $ Gen.int $ Range.linear 0 30
            let text = plainText report
            plainText (takeStyled n report) === T.take n text
            plainText (dropStyled n report) === T.drop n text
            takeStyled n report <> dropStyled n report === report
            plainText (stripStartStyled report) === T.stripStart text
            plainText (stripEndStyled report) === T.stripEnd text
            plainText (justifyLeftStyled n report) === T.justifyLeft n ' ' text
            plainText (mapStyled succ report) === T.map succ text
            marks (mapStyled succ report) === marks report
        , testCase "a mark kept through a cut" $ do
            pieces (takeStyled 4 $ "ab" <> emphasise Focus "cdef") @?= [(Nothing, "ab"), (Just Focus, "cd")]
            pieces (dropStyled 3 $ "ab" <> emphasise Focus "cdef") @?= [(Just Focus, "def")]
            pieces (stripEndStyled $ emphasise Failure "x  " <> "  ") @?= [(Just Failure, "x")]
        ]
  where
    marks = map fst . pieces


-- | Text in pieces, some marked, with spaces to strip.
styled :: Gen Styled
styled = mconcat <$> Gen.list (Range.linear 0 8) part
  where
    part = do
        text <- Gen.text (Range.linear 0 6) $ Gen.element (" abcFAIL" :: String)
        mark <- Gen.maybe $ Gen.element [minBound .. maxBound]
        pure $ maybe (plain text) (`emphasise` text) mark
