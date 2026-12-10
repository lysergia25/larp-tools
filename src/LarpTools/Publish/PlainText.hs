{- | The install text as the zip's plain @INSTALL-UPDATE.txt@: markdown
headings as upper-case titles, each paragraph or list entry joined and
wrapped again at 72 columns (filled-in names change line lengths), never
inside a word, so a URL stays whole; a line that is one code span stays
as it is, so a command can be copied. 'wrap' is Python's
@textwrap.wrap@ with @break_on_hyphens@ and @break_long_words@ off, as
release-notes.py used it.
-}
module LarpTools.Publish.PlainText
    ( installPlainText
    , wrap
    ) where

import Data.Char (isDigit, isSpace)
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Publish.Markup (markdownToPlain)


-- | The install markdown as plain text, every line ending in a newline.
installPlainText :: Text -> Text
installPlainText md = T.unlines $ go [] $ T.lines md
  where
    -- entry: the current paragraph's or list entry's lines, newest first.
    go entry = \case
        [] -> flush entry
        line : more
            | "#" `T.isPrefixOf` line ->
                let title = T.strip $ T.dropWhile (== '#') line
                 in flush entry <> [T.toUpper title, T.replicate (T.length title) "="] <> go [] more
            | T.null stripped -> flush entry <> [""] <> go [] more
            | "`" `T.isPrefixOf` stripped && "`" `T.isSuffixOf` stripped && null entry ->
                markdownToPlain stripped : go [] more
            | startsEntry stripped -> flush entry <> go [markdownToPlain stripped] more
            | otherwise -> go (markdownToPlain stripped : entry) more
          where
            stripped = T.strip line
    flush entry
        | null entry = []
        | otherwise =
            let text = T.unwords $ reverse entry
             in wrap 72 (T.replicate (entryMarker text) " ") text


-- | The width of a list entry's marker (@- @ or @N. @), 0 for a
-- paragraph: the hang of its wrapped lines.
entryMarker :: Text -> Int
entryMarker text
    | "- " `T.isPrefixOf` text = 2
    | (digits, rest) <- T.span isDigit text
    , not (T.null digits)
    , ". " `T.isPrefixOf` rest =
        T.length digits + 2
    | otherwise = 0


-- | Whether a stripped line starts a list entry.
startsEntry :: Text -> Bool
startsEntry = (> 0) . entryMarker


-- | Python's @textwrap.wrap(text, width, subsequent_indent=hang,
-- break_on_hyphens=False, break_long_words=False)@: words and runs of
-- white space are chunks; each line takes chunks while they fit, white
-- space is dropped at the ends of lines (not before the first), and a
-- word longer than the line goes on a line of its own.
wrap :: Int -> Text -> Text -> [Text]
wrap width hang text = go False chunks
  where
    chunks = T.groupBy (\a b -> isSpace a == isSpace b) $ T.map (\c -> if c `elem` ("\t\n\v\f\r" :: String) then ' ' else c) text
    blank = T.all isSpace
    -- emitted: whether a line was made yet (Python's "if lines").
    go _ [] = []
    go emitted cs =
        let indent = if emitted then hang else ""
            room = width - T.length indent
            cs' = if emitted then dropBlank cs else cs
            (taken, rest) = fill room 0 cs'
            (taken', rest') = case (taken, rest) of
                ([], long : more) | T.length long > room -> ([long], more)
                _ -> (taken, rest)
            line = reverse $ dropWhile blank $ reverse taken'
         in if null line
                then go emitted rest'
                else (indent <> T.concat line) : go True rest'
    dropBlank = \case
        c : more | blank c -> more
        cs -> cs
    fill room used = \case
        c : more
            | used + T.length c <= room ->
                let (taken, rest) = fill room (used + T.length c) more in (c : taken, rest)
        rest -> ([], rest)
