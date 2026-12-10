{- | A pull request's diff as review comments need it: per file, the hunks
and the lines each side has in them. 'parsePrDiff' reads the forge's
@.diff@ (git's unified format) and ties it to the head it was read at;
'locate' is the only way to build a 'DiffPosition', so a comment can only
be posted where the diff at that head has a line for it.
-}
module LarpTools.Review.Diff
    ( -- * Diffs
      PrDiff
    , parsePrDiff
    , diffHead
    , DiffParseError (..)
    , describeDiffParseError

      -- * Comment targets
    , Side (..)
    , CommentTarget (..)
    , DiffPosition
    , positionHead
    , positionPath
    , positionSide
    , positionLine
    , positionExtraLines
    , locate
    , NotInDiff (..)
    , describeNotInDiff
    ) where

import Control.Applicative ((<|>))
import Data.Char (chr, isOctDigit)
import Data.List (find)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Numeric.Natural (Natural)
import Text.Read (readMaybe)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Forge.Types (Sha)


-- | A parsed diff and the head it was read at.
data PrDiff = PrDiff
    { headSha :: Sha
    , files :: Map Text FileDiff
    }
    deriving stock (Eq, Show)


-- | One file's part of a diff: its hunks, or none (a binary file, a mode
-- change or a pure rename).
data FileDiff
    = NoHunks
    | Hunks [Hunk]
    deriving stock (Eq, Show)


-- | One hunk's ranges: the old file's lines @oldStart@ to
-- @oldStart + oldCount - 1@ (its context and removed lines) and the new
-- file's @newStart@ to @newStart + newCount - 1@ (context and added).
data Hunk = Hunk
    { oldStart :: Natural
    , oldCount :: Natural
    , newStart :: Natural
    , newCount :: Natural
    }
    deriving stock (Eq, Show)


-- | The head the diff was read at.
diffHead :: PrDiff -> Sha
diffHead d = d.headSha


-- | Why a diff could not be read; names the line.
data DiffParseError
    = -- | A hunk header that does not parse: the line number and text.
      BadHunkHeader Int Text
    | -- | A hunk ended before its header's counts were met.
      HunkCutShort Int
    | -- | A line inside a hunk that is not context, added or removed.
      BadHunkLine Int Text
    | -- | A file whose path could not be read from its headers.
      NoPath Int
    deriving stock (Eq, Show)


-- | One line for a person.
describeDiffParseError :: DiffParseError -> Text
describeDiffParseError = \case
    BadHunkHeader n line -> "diff line " <> tshow n <> ": not a hunk header: " <> line
    HunkCutShort n -> "diff line " <> tshow n <> ": a hunk ends before its header's line counts"
    BadHunkLine n line -> "diff line " <> tshow n <> ": not a context, added or removed line: " <> line
    NoPath n -> "diff line " <> tshow n <> ": no file path in the file's headers"


-- | Read a @.diff@ taken at a head. A file is keyed by its new path, or
-- its old one when it was deleted.
parsePrDiff :: Sha -> Text -> Either DiffParseError PrDiff
parsePrDiff headSha text = PrDiff headSha . Map.fromList <$> fileDiffs (zip [1 ..] $ T.lines text)


-- | The file sections, each from its @diff --git@ line to the next.
fileDiffs :: [(Int, Text)] -> Either DiffParseError [(Text, FileDiff)]
fileDiffs = \case
    [] -> Right []
    (n, line) : rest
        | "diff --git " `T.isPrefixOf` line -> do
            let (headers, body) = break (isHunkOrNext . snd) rest
            path <- maybe (Left $ NoPath n) Right $ filePath line $ map snd headers
            (hunks, after) <- hunksOf body
            more <- fileDiffs after
            pure $ (path, if null hunks then NoHunks else Hunks hunks) : more
        | otherwise -> fileDiffs rest
  where
    isHunkOrNext l = "@@ " `T.isPrefixOf` l || "diff --git " `T.isPrefixOf` l


-- | A file's hunks, and the lines after them.
hunksOf :: [(Int, Text)] -> Either DiffParseError ([Hunk], [(Int, Text)])
hunksOf = \case
    (n, line) : rest | "@@ " `T.isPrefixOf` line -> do
        hunk <- maybe (Left $ BadHunkHeader n line) Right $ hunkHeader line
        after <- hunkBody n hunk.oldCount hunk.newCount rest
        (more, after') <- hunksOf after
        pure (hunk : more, after')
    other -> Right ([], other)


-- | Consume a hunk's lines by its counts; @\\ No newline at end of file@
-- lines count for neither side.
hunkBody :: Int -> Natural -> Natural -> [(Int, Text)] -> Either DiffParseError [(Int, Text)]
hunkBody start old new rows = case rows of
    _ | old == 0 && new == 0 -> Right $ dropWhile (("\\" `T.isPrefixOf`) . snd) rows
    [] -> Left $ HunkCutShort start
    (n, line) : rest -> case T.uncons line of
        Just (' ', _) | old > 0 && new > 0 -> hunkBody start (old - 1) (new - 1) rest
        Nothing | old > 0 && new > 0 -> hunkBody start (old - 1) (new - 1) rest
        Just ('-', _) | old > 0 -> hunkBody start (old - 1) new rest
        Just ('+', _) | new > 0 -> hunkBody start old (new - 1) rest
        Just ('\\', _) -> hunkBody start old new rest
        _ -> Left $ BadHunkLine n line


-- | @\@\@ -a,b +c,d \@\@ ...@; a missing count is 1.
hunkHeader :: Text -> Maybe Hunk
hunkHeader line = case T.words line of
    "@@" : old : new : "@@" : _ -> do
        (oldStart, oldCount) <- range '-' old
        (newStart, newCount) <- range '+' new
        pure Hunk {oldStart, oldCount, newStart, newCount}
    _ -> Nothing
  where
    range sign word = do
        (c, digits) <- T.uncons word
        if c /= sign
            then Nothing
            else case T.splitOn "," digits of
                [s] -> (,1) <$> number s
                [s, k] -> (,) <$> number s <*> number k
                _ -> Nothing
    number = readMaybe . T.unpack


-- | The path from a file's headers: @+++ b/...@, else @--- a/...@ (a
-- deleted file), else @rename to@, else the @diff --git@ line itself.
filePath :: Text -> [Text] -> Maybe Text
filePath gitLine headers =
    firstJust
        [ side "+++ " "b/"
        , side "--- " "a/"
        , unquote <$> (T.stripPrefix "rename to " =<< find ("rename to " `T.isPrefixOf`) headers)
        , fromGitLine =<< T.stripPrefix "diff --git " gitLine
        ]
  where
    side marker prefix = do
        raw <- unquote <$> (T.stripPrefix marker =<< find (marker `T.isPrefixOf`) headers)
        if raw == "/dev/null" then Nothing else T.stripPrefix prefix raw
    firstJust = foldr (<|>) Nothing
    -- "a/P b/P" with the same P on both sides, quoted or not.
    fromGitLine rest
        | Just inner <- T.stripPrefix "\"a/" rest =
            let (p, after) = T.breakOn "\" \"b/" inner
             in if T.null after then Nothing else Just $ unquote $ "\"" <> p <> "\""
        | Just inner <- T.stripPrefix "a/" rest =
            let half = (T.length inner - 3) `div` 2
                (p, after) = T.splitAt half inner
             in if after == " b/" <> p then Just p else Nothing
        | otherwise = Nothing


-- | git's C-style quoting of unusual paths: @"..."@ with backslash
-- escapes, octal ones being bytes of UTF-8.
unquote :: Text -> Text
unquote raw = case T.stripSuffix "\"" =<< T.stripPrefix "\"" raw of
    Nothing -> raw
    Just inner -> TE.decodeUtf8With TE.lenientDecode $ BS.pack $ go $ T.unpack inner
  where
    go = \case
        [] -> []
        '\\' : a : b : c : rest | all isOctDigit [a, b, c] -> toEnum (read ['0', 'o', a, b, c]) : go rest
        '\\' : c : rest -> fromIntegral (fromEnum $ escaped c) : go rest
        c : rest -> BS.unpack (TE.encodeUtf8 $ T.singleton c) <> go rest
    escaped = \case
        'n' -> '\n'
        't' -> '\t'
        'a' -> chr 7
        'b' -> chr 8
        'f' -> chr 12
        'v' -> chr 11
        'r' -> '\r'
        c -> c


-- | Which side of the diff a comment is on.
data Side
    = -- | The new file: an added or context line.
      NewSide
    | -- | The old file: a removed or context line.
      OldSide
    deriving stock (Eq, Show, Bounded, Enum)


-- | Where a comment asks to go: a file, a side, a line, and for a range
-- the line it starts at (on the same side).
data CommentTarget = CommentTarget
    { path :: Text
    , side :: Side
    , line :: Natural
    , start :: Maybe Natural
    -- ^ Below 'line'.
    }
    deriving stock (Eq, Show)


-- | A target the diff has lines for, at the head the diff was read at:
-- the first line, and how many lines after it the comment also covers.
data DiffPosition = DiffPosition
    { atHead :: Sha
    , filePathOf :: Text
    , sideOf :: Side
    , firstLine :: Natural
    , extraLines :: Natural
    }
    deriving stock (Eq, Show)


-- | The head the position was checked at.
positionHead :: DiffPosition -> Sha
positionHead p = p.atHead


-- | The file.
positionPath :: DiffPosition -> Text
positionPath p = p.filePathOf


-- | The side.
positionSide :: DiffPosition -> Side
positionSide p = p.sideOf


-- | The first line the comment covers.
positionLine :: DiffPosition -> Natural
positionLine p = p.firstLine


-- | How many lines after the first the comment also covers.
positionExtraLines :: DiffPosition -> Natural
positionExtraLines p = p.extraLines


-- | Why a target has no place in the diff.
data NotInDiff
    = FileNotInDiff
    | -- | The file is in the diff with no hunks (binary, mode, rename).
      NoPatch
    | -- | No hunk has the line on that side.
      OutsideHunk
    | -- | The range's ends are in different hunks.
      RangeAcrossHunks
    deriving stock (Eq, Show, Bounded, Enum)


-- | One phrase for a person.
describeNotInDiff :: NotInDiff -> Text
describeNotInDiff = \case
    FileNotInDiff -> "file is not in the pull request's diff"
    NoPatch -> "the diff has no lines for this file (binary, mode change or rename only)"
    OutsideHunk -> "line is not an added, removed or context line of a hunk on that side"
    RangeAcrossHunks -> "the range's first and last lines are in different hunks"


-- | Place a target in the diff: its line, and its start line for a range,
-- inside one hunk on its side.
locate :: PrDiff -> CommentTarget -> Either NotInDiff DiffPosition
locate diff target = do
    fileDiff <- maybe (Left FileNotInDiff) Right $ Map.lookup target.path diff.files
    hunks <- case fileDiff of
        NoHunks -> Left NoPatch
        Hunks hs -> Right hs
    let first = fromMaybe target.line target.start
        holding l = find (covers l) hunks
    case (holding first, holding target.line) of
        (Just a, Just b)
            | a == b ->
                Right
                    DiffPosition
                        { atHead = diff.headSha
                        , filePathOf = target.path
                        , sideOf = target.side
                        , firstLine = first
                        , extraLines = target.line - first
                        }
            | otherwise -> Left RangeAcrossHunks
        _ -> Left OutsideHunk
  where
    covers l hunk = case target.side of
        NewSide -> l >= hunk.newStart && l < hunk.newStart + hunk.newCount
        OldSide -> l >= hunk.oldStart && l < hunk.oldStart + hunk.oldCount


tshow :: (Show a) => a -> Text
tshow = T.pack . show
