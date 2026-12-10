{- | Draft titles: the forge's prefix check, and the tool's mark and its
removal, as units and as properties over generated titles.
-}
module LarpTools.Pull.DraftTest
    ( tests
    ) where

import Data.Char (isAsciiUpper, toLower)
import Data.Maybe (isJust)
import Data.Text (Text)
import Hedgehog (Gen, assert, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Pull.Draft (draftPrefixes, draftTitle, hasDraftPrefix, readyTitle)


tests :: TestTree
tests =
    testGroup
        "Pull.Draft"
        [ testCase "the default prefixes, in any case, at the start only" $ do
            map hasDraftPrefix ["WIP: x", "wip:x", "Wip:  x", "[WIP] x", "[wip]x", "WIP:"]
                @?= replicate 6 True
            map hasDraftPrefix ["WIPx", "WIP x", "x WIP: y", " WIP: x", "[WIP x", "Draft: x", ""]
                @?= replicate 7 False
        , testCase "ready: the prefix and the spaces after it go; the rest stays as it was" $ do
            map readyTitle ["WIP: Fix it", "wip:Fix it", "[WIP]   Fix: it", "WIP: WIP: twice", "WIP:", "Fix it"]
                @?= [Just "Fix it", Just "Fix it", Just "Fix: it", Just "WIP: twice", Just "", Nothing]
        , testProperty "marking a title and readying it gives the title back" $ property $ do
            title <- forAll titles
            readyTitle (draftTitle title) === Just title
        , testProperty "a marked title is a draft by the forge's check" $ property $ do
            title <- forAll titles
            assert $ hasDraftPrefix $ draftTitle title
        , testProperty "readying finds a prefix exactly when the forge's check does" $ property $ do
            title <- forAll prefixed
            isJust (readyTitle title) === hasDraftPrefix title
        ]


-- | Titles as given: no space at the start (the tool refuses one).
titles :: Gen Text
titles = do
    rest <- Gen.text (Range.linear 0 40) Gen.unicode
    first <- Gen.filter (/= ' ') Gen.unicode
    pure $ T.stripStart $ T.cons first rest


-- | Titles near the prefixes: a prefix in a random case, cut short or
-- not, then anything.
prefixed :: Gen Text
prefixed = do
    prefix <- Gen.element draftPrefixes
    cased <- T.pack <$> traverse (\c -> Gen.element [c, toLowerAscii c]) (T.unpack prefix)
    cut <- Gen.int (Range.linear 0 (T.length cased))
    rest <- Gen.text (Range.linear 0 10) $ Gen.frequency [(3, Gen.element (" WIP:[]wip" :: String)), (1, Gen.unicode)]
    Gen.element [T.take cut cased <> rest, cased <> rest, rest]
  where
    toLowerAscii c
        | isAsciiUpper c = toLower c
        | otherwise = c
