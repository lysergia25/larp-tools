{- | The one-line-per-paragraph check: which lines continue the line
before them, with the Markdown blocks it must let through, and a
property over generated bodies.
-}
module LarpTools.Review.WrapTest
    ( tests
    ) where

import Data.Text (Text)
import Hedgehog (Gen, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Review.Wrap (WrappedLine (..), wrappedLines)


tests :: TestTree
tests =
    testGroup
        "Review.Wrap"
        [ testCase "a paragraph wrapped at a width: every line after the first" $
            flagged "This change makes the loader\nread the file once and\nkeep it.\n" @?= [2, 3]
        , testCase "one line per paragraph, blank lines between (control)" $
            flagged "This change makes the loader read the file once.\n\nIt keeps it.\n" @?= []
        , testCase "lists, quotes, headings, tables, rules and HTML start their own lines" $
            flagged
                ( T.unlines
                    [ "Changes:"
                    , "- one"
                    , "- two"
                    , "* three"
                    , "1. four"
                    , "2) five"
                    , "> quoted"
                    , "> more quoted"
                    , "## Heading"
                    , "Text after a heading."
                    , "| a | b |"
                    , "|---|---|"
                    , "---"
                    , "<details>"
                    , "<summary>x</summary>"
                    ]
                )
                @?= []
        , testCase "a list item or a quote continued on a plain line is wrapped" $ do
            flagged "- an item that goes\n  on to a second line\n" @?= [2]
            flagged "> a quote that goes\non lazily\n" @?= [2]
        , testCase "fenced code is never checked, and the fence closes" $ do
            flagged "Run:\n\n```sh\nmake\nmake test\n```\n\nThen it\nwraps.\n" @?= [9]
            flagged "~~~\na\nb\n~~~\n" @?= []
        , testCase "lines indented four spaces or a tab are code" $
            flagged "Code:\n\n    a\n    b\n\tc\n" @?= []
        , testCase "carriage returns do not hide a wrap" $
            flagged "one\r\ntwo\r\n" @?= [2]
        , testCase "the flagged line's text is kept for the message" $
            wrappedLines "a\nb" @?= [WrappedLine 2 "b"]
        , testProperty "paragraphs of one line each pass; joining two lines of one flags exactly that line" $ property $ do
            paragraphs <- forAll $ Gen.list (Range.linear 1 6) sentence
            let body = T.intercalate "\n\n" paragraphs
            flagged body === []
            i <- forAll $ Gen.int (Range.linear 0 (length paragraphs - 1))
            extra <- forAll sentence
            let broken = T.intercalate "\n\n" [if j == i then p <> "\n" <> extra else p | (j, p) <- zip [0 ..] paragraphs]
            flagged broken === [2 * i + 2]
        ]


-- | The numbers of the lines flagged.
flagged :: Text -> [Int]
flagged = map (.lineNumber) . wrappedLines


-- | Plain prose: words of letters, no Markdown at the start.
sentence :: Gen Text
sentence = T.unwords <$> Gen.list (Range.linear 1 8) (Gen.text (Range.linear 1 8) Gen.alpha)
