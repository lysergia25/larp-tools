{- | Diff parsing and 'locate'. The properties compare 'locate' on
generated diffs with an independent model: a line walker in the manner of
the old @review-comments.py@, which collects each hunk's lines per side by
reading the rendered text line by line from the header's start numbers.
-}
module LarpTools.Review.DiffTest
    ( tests
    ) where

import Control.Monad (forM_)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.Set (Set)
import Data.Text (Text)
import Hedgehog (Gen, Property, annotate, assert, failure, forAll, property, success, (===))
import Numeric.Natural (Natural)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.ByteString.Lazy qualified as LBS
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertLeft, assertRight)
import LarpTools.Build (fullSha)
import LarpTools.Fixture (fixtureFile)
import LarpTools.Review.Diff
    ( CommentTarget (..)
    , DiffParseError (..)
    , NotInDiff (..)
    , Side (..)
    , diffHead
    , locate
    , parsePrDiff
    , positionExtraLines
    , positionHead
    , positionLine
    , positionPath
    , positionSide
    )


tests :: TestTree
tests =
    testGroup
        "Review.Diff"
        [ testCase "the fixture: added, context and removed lines in one hunk are found" $ do
            diff <- fixtureDiff
            diffHead diff @?= head'
            pos <- assertRight $ locate diff $ target "src/a.rs" NewSide 11 Nothing
            (positionPath pos, positionSide pos, positionLine pos, positionExtraLines pos, positionHead pos)
                @?= ("src/a.rs", NewSide, 11, 0, head')
            range <- assertRight $ locate diff $ target "src/a.rs" NewSide 13 (Just 12)
            (positionLine range, positionExtraLines range) @?= (12, 1)
            old <- assertRight $ locate diff $ target "src/a.rs" OldSide 40 Nothing
            positionSide old @?= OldSide
        , testCase "the old not-in-diff cases: outside a hunk, no patch, not in the PR, a range across hunks" $ do
            diff <- fixtureDiff
            locate diff (target "src/a.rs" NewSide 20 Nothing) `failsWith` OutsideHunk
            locate diff (target "big.bin" NewSide 1 Nothing) `failsWith` NoPatch
            locate diff (target "src/b.rs" NewSide 11 Nothing) `failsWith` FileNotInDiff
            locate diff (target "src/a.rs" NewSide 41 (Just 13)) `failsWith` RangeAcrossHunks
            -- A removed line has no new-side number: 40 is outside both
            -- new-side ranges (10-13, 41-42).
            locate diff (target "src/a.rs" NewSide 40 Nothing) `failsWith` OutsideHunk
        , testCase "deleted, renamed and quoted paths; content that looks like a header" $ do
            diff <- fixtureDiff
            _ <- assertRight $ locate diff $ target "src/gone.rs" OldSide 2 Nothing
            locate diff (target "src/gone.rs" NewSide 1 Nothing) `failsWith` OutsideHunk
            _ <- assertRight $ locate diff $ target "src/new name.rs" NewSide 1 Nothing
            locate diff (target "src/old name.rs" NewSide 1 Nothing) `failsWith` FileNotInDiff
            _ <- assertRight $ locate diff $ target "src/caf\233.rs" NewSide 2 Nothing
            locate diff (target "src/caf\233.rs" OldSide 1 Nothing) `failsWith` OutsideHunk
        , testCase "a hunk shorter than its header, and a bad header, are refused with the line" $ do
            err <- assertLeft $ parsePrDiff head' "diff --git a/x b/x\n--- a/x\n+++ b/x\n@@ -1,3 +1,3 @@\n a\n"
            err @?= HunkCutShort 4
            bad <- assertLeft $ parsePrDiff head' "diff --git a/x b/x\n--- a/x\n+++ b/x\n@@ -1,x +1 @@\n a\n"
            bad @?= BadHunkHeader 4 "@@ -1,x +1 @@"
            junk <- assertLeft $ parsePrDiff head' "diff --git a/x b/x\n--- a/x\n+++ b/x\n@@ -1,2 +1,2 @@\n a\n?b\n"
            junk @?= BadHunkLine 6 "?b"
        , testProperty "locate accepts exactly what the line walker finds in one hunk" locateMatchesWalker
        , testProperty "an unknown file is never in the diff" $ property $ do
            files <- forAll genFiles
            diff <- either (\e -> annotate (show e) >> failure) pure $ parsePrDiff head' $ renderDiff files
            side <- forAll Gen.enumBounded
            line <- forAll $ Gen.integral $ Range.linear 1 40
            locate diff (target "not/a/file.rs" side line Nothing) === Left FileNotInDiff
        ]
  where
    head' = fullSha "abcdef12"
    fixtureDiff = do
        raw <- fixtureFile "pull.diff"
        assertRight $ parsePrDiff head' $ TE.decodeUtf8 $ LBS.toStrict raw
    failsWith result expected = case result of
        Left why -> why @?= expected
        Right pos -> assertFailure $ "expected " <> show expected <> ", got " <> show pos


target :: Text -> Side -> Natural -> Maybe Natural -> CommentTarget
target path side line start = CommentTarget {path, side, line, start}


-- | Every target on a grid over each generated file, both sides, single
-- lines and ranges, checked against the walker.
locateMatchesWalker :: Property
locateMatchesWalker = property $ do
    files <- forAll genFiles
    let text = renderDiff files
    annotate $ T.unpack text
    diff <- either (\e -> annotate (show e) >> failure) pure $ parsePrDiff (fullSha "abcdef12") text
    let model = walk text
    forM_ files $ \file -> forM_ [NewSide, OldSide] $ \side ->
        forM_ [1 .. maxLine] $ \line -> forM_ (Nothing : map Just [1 .. line - 1]) $ \start -> do
            let first = fromMaybe line start
                hunks = fromMaybe [] $ lookup file.path model
                inOne = isJust $ find (\h -> Set.member line (sideOf side h) && Set.member first (sideOf side h)) hunks
            case locate diff (target file.path side line start) of
                Right pos
                    | inOne -> (positionLine pos, positionExtraLines pos) === (first, line - first)
                    | otherwise -> annotate (show (file.path, side, line, start)) >> failure
                Left _
                    | inOne -> annotate (show (file.path, side, line, start)) >> failure
                    | otherwise -> success
    assert True
  where
    maxLine = 30
    sideOf = \case
        NewSide -> snd
        OldSide -> fst


-- | A generated file: its path and hunks, each a gap of unchanged lines
-- before it and its lines.
data GenFile = GenFile
    { path :: Text
    , hunks :: [(Natural, [Op])]
    }
    deriving stock (Show)


data Op
    = Keep Text
    | Add Text
    | Del Text
    deriving stock (Show)


genFiles :: Gen [GenFile]
genFiles = do
    n <- Gen.int $ Range.linear 1 3
    mapM genFile [1 .. n]
  where
    genFile i = do
        hunks <- Gen.list (Range.linear 1 3) $ (,) <$> Gen.integral (Range.linear 0 4) <*> Gen.list (Range.linear 1 6) genOp
        pure GenFile {path = "src/f" <> T.pack (show i) <> ".rs", hunks}
    genOp = Gen.choice [Keep <$> content, Add <$> content, Del <$> content]
    -- Content may itself start with a diff marker.
    content = Gen.element ["x", "-x", "+x", "--", "++ y", "@@ z", ""]


-- | The files as git prints a diff: headers, then each hunk's header with
-- its ranges (a count of 1 left out, an empty side's start one before).
renderDiff :: [GenFile] -> Text
renderDiff = T.unlines . concatMap file
  where
    file f =
        ["diff --git a/" <> f.path <> " b/" <> f.path, "index 1111111..2222222 100644", "--- a/" <> f.path, "+++ b/" <> f.path]
            <> go 1 1 f.hunks
    go _ _ [] = []
    go old new ((gap, ops) : rest) =
        let oldStart = old + gap
            newStart = new + gap
            oldCount = fromIntegral $ length [() | op <- ops, not (isAdd op)]
            newCount = fromIntegral $ length [() | op <- ops, not (isDel op)]
         in header oldStart oldCount newStart newCount
                : map opLine ops
                    <> go (oldStart + oldCount) (newStart + newCount) rest
    header os oc ns nc = "@@ -" <> range os oc <> " +" <> range ns nc <> " @@"
    range :: Natural -> Natural -> Text
    range start count
        | count == 1 = tshow start
        | count == 0 = tshow (start - 1) <> ",0"
        | otherwise = tshow start <> "," <> tshow count
    opLine = \case
        Keep t -> " " <> t
        Add t -> "+" <> t
        Del t -> "-" <> t
    isAdd = \case
        Add _ -> True
        _ -> False
    isDel = \case
        Del _ -> True
        _ -> False
    tshow :: (Show a) => a -> Text
    tshow = T.pack . show


-- | The model: walk the text; per file, per hunk, the old and new line
-- numbers its lines carry, counted from the header's starts.
walk :: Text -> [(Text, [(Set Natural, Set Natural)])]
walk = finish . foldl step (Nothing, []) . T.lines
  where
    step (current, done) line
        | Just rest <- T.stripPrefix "diff --git a/" line =
            (Just (T.takeWhile (/= ' ') rest, [], Nothing), close current done)
        | otherwise = case current of
            Nothing -> (Nothing, done)
            Just (path, hunks, open) -> (Just $ inFile path hunks open line, done)
    inFile path hunks open line
        | Just (old, new) <- starts line = (path, closeHunk hunks open, Just (old, new, Set.empty, Set.empty))
        | Just (old, new, ls, rs) <- open = case T.uncons line of
            Just (' ', _) -> (path, hunks, Just (old + 1, new + 1, Set.insert old ls, Set.insert new rs))
            Just ('+', _) -> (path, hunks, Just (old, new + 1, ls, Set.insert new rs))
            Just ('-', _) -> (path, hunks, Just (old + 1, new, Set.insert old ls, rs))
            _ -> (path, hunks, open)
        | otherwise = (path, hunks, open)
    closeHunk hunks = maybe hunks (\(_, _, ls, rs) -> hunks <> [(ls, rs)])
    close current done = maybe done (\(p, hs, open) -> done <> [(p, closeHunk hs open)]) current
    finish (current, done) = close current done
    starts line = case T.words line of
        "@@" : old : new : "@@" : _ -> (,) <$> start '-' old <*> start '+' new
        _ -> Nothing
    start sign word = case T.uncons word of
        Just (c, rest) | c == sign -> Just $ read $ T.unpack $ T.takeWhile (/= ',') rest
        _ -> Nothing
