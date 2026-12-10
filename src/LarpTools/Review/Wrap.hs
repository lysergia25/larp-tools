{- | Bodies go to the forge with one line per paragraph: Forgejo, like
GitHub, keeps a comment's line breaks, so a paragraph wrapped at a width
shows as ragged short lines. 'wrappedLines' finds lines that continue the
line before them. It is conservative: lines in fenced code, lines that
start a Markdown block (a list item, a quote, a heading, a table row,
HTML, a rule) and lines indented four spaces or more (code) are never
flagged.
-}
module LarpTools.Review.Wrap
    ( WrappedLine (..)
    , wrappedLines
    , describeWrapped
    ) where

import Data.Char (isDigit, isSpace)
import Data.Text (Text)

import Data.Text qualified as T


-- | A line that continues the one before it: its number (from 1) and
-- text.
data WrappedLine = WrappedLine
    { lineNumber :: Int
    , text :: Text
    }
    deriving stock (Eq, Show)


-- | What a line is, for the check.
data Kind
    = Blank
    | Fence
    | -- | Code, a heading, a table row, HTML, a rule: may be followed by
      -- anything.
      Standalone
    | -- | A list item or a quote: a plain line after it continues it.
      Opener
    | Prose


-- | Every line that continues the line before it.
wrappedLines :: Text -> [WrappedLine]
wrappedLines body = go False Blank $ zip [1 ..] $ T.lines $ T.replace "\r" "" body
  where
    go _ _ [] = []
    go fenced previous ((n, line) : rest) = case kind line of
        Fence -> go (not fenced) Blank rest
        _ | fenced -> go fenced Blank rest
        Prose
            | continues previous -> WrappedLine n line : go fenced Prose rest
        k -> go fenced k rest
    continues = \case
        Prose -> True
        Opener -> True
        _ -> False


-- | Sort one line.
kind :: Text -> Kind
kind line
    | T.all isSpace line = Blank
    | indent >= 4 || "\t" `T.isPrefixOf` line = Standalone
    | any (`T.isPrefixOf` stripped) ["```", "~~~"] = Fence
    | any (`T.isPrefixOf` stripped) ["#", "|", "<"] = Standalone
    | isRule = Standalone
    | any (`T.isPrefixOf` stripped) ["- ", "* ", "+ ", ">"] || numbered = Opener
    | otherwise = Prose
  where
    indent = T.length $ T.takeWhile (== ' ') line
    stripped = T.stripStart line
    isRule = T.length compact >= 3 && any (\c -> T.all (== c) compact) ['-', '*', '_']
    compact = T.filter (not . isSpace) stripped
    numbered =
        let (digits, after) = T.span isDigit stripped
         in not (T.null digits) && any (`T.isPrefixOf` after) [". ", ") "]


-- | Lines for a person.
describeWrapped :: [WrappedLine] -> [Text]
describeWrapped ws =
    "the body is wrapped: write each paragraph on one line (the forge keeps line breaks); these lines continue the line before:"
        : ["  line " <> T.pack (show w.lineNumber) <> ": " <> w.text | w <- ws]
