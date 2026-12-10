{- | The removal analysis on logs written line by line (larp's formats,
invented values): the stuck submission, the dedupe, where the notes go,
what counts as before the stop. Each rule beside a decoy it must pass
over; properties for the dedupe and for the order lines come in.
-}
module LarpTools.PlayLog.RemovalTest
    ( tests
    ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import GHC.Stack (HasCallStack)
import Hedgehog (Gen, annotateShow, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.List qualified as List
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains)
import LarpTools.PlayLog.Line
    ( CardState (..)
    , Context (..)
    , Event (..)
    , Failure (..)
    , FlightList (..)
    , Phase (..)
    , Pipeline (..)
    , Program (..)
    , StallHead (..)
    , SubmissionNo (..)
    , parseLine
    )
import LarpTools.PlayLog.LineTest (stampAt, traced)
import LarpTools.PlayLog.Removal
    ( CardTimesWindow (..)
    , ChosenBy (..)
    , FailureFacts (..)
    , Flight (..)
    , LastNoted (..)
    , PassUse (..)
    , ProgramUse (..)
    , Removal (..)
    , Standing (..)
    , Stuck (..)
    , StuckList (..)
    , Submitting (..)
    , ZoneRow (..)
    , analyse
    , chooseStuck
    , dedupe
    , programUses
    )
import LarpTools.PlayLog.Scan (LastFrame (..), Said (..), StallReport (..), finishScan, scanLine, startScan)


tests :: TestTree
tests =
    testGroup
        "PlayLog.Removal"
        [ testGroup "the stuck submission" stuckTests
        , testGroup "said twice, counted once" dedupeTests
        , testGroup "the notes" noteTests
        , testGroup "before the stop" beforeTests
        , testGroup "bursts" burstTests
        , testProperty "dedupe is idempotent, keeps order, and keeps one of each" $ property $ do
            said <- forAll $ Gen.list (Range.linear 0 40) saidGen
            let once = dedupe said
            dedupe once === once
            once `List.isSubsequenceOf` said === True
            let keys = mapMaybe (key . (.event)) once
            length (List.nub keys) === length keys
        , testProperty "the stuck one, its lists and their notes do not depend on the order of lines said at one time" $ property $ do
            lines' <- forAll $ Gen.shuffle flightLines
            finished <- forAll $ Gen.element [500, 501, 502]
            let said = failing ("host GPU device removed after 3 submissions sent ahead of 6 lists" <> noteText)
                got = stuckOf $ removalOf $ start <> lines' <> context finished <> said
            annotateShow got
            got === stuckOf (removalOf $ start <> flightLines <> context finished <> said)
        , testProperty "chooseStuck: the counters' oldest unfinished when said, else the smallest said, in any order" $ property $ do
            numbers <- forAll $ Gen.list (Range.linear 0 8) (SubmissionNo <$> Gen.integral (Range.linear 1 20))
            finished <- forAll $ Gen.maybe $ Gen.integral (Range.linear 0 20)
            shuffled <- forAll $ Gen.shuffle numbers
            let ctx = Context BetweenSubmissions CardNotSaid 0 1 (Just 99) . Just <$> finished
                expected = case finished of
                    Just f | SubmissionNo (f + 1) `elem` numbers -> Just (SubmissionNo (f + 1), ByCounters)
                    _ | not (null numbers) -> Just (minimum numbers, OldestFlight)
                    Just f -> Just (SubmissionNo (f + 1), ByCounters)
                    Nothing -> Nothing
            chooseStuck ctx shuffled === expected
        ]
  where
    -- What makes two lines one said twice.
    key = \case
        FailureSaid _ f -> Just $ Left f.text
        FailureEchoed f -> Just $ Left f.text
        FlightListSaid _ _ l -> Just $ Right (l.submission, l.index)
        _ -> Nothing
    stuckOf r = (\s -> (s.number, [(l.index, l.lastNoted) | l <- s.lists], s.programs)) <$> r.stuck


------------------------------------------------------------------------
-- The log the tests vary

time :: Integer -> UTCTime
time s = stampAt s 0


host :: Integer -> Text -> ByteString
host s = traced (time s) "ERROR" "larp_gpu::host"


hexA, hexB, hexC, hexD, hexE :: Text
hexA = "aaaa000000000001"
hexB = "bbbb000000000002"
hexC = "cccc000000000003"
hexD = "dddd000000000004"
hexE = "eeee000000000005"


-- | The frame lines before the removal.
start :: [ByteString]
start =
    [ traced (time 40) "INFO" "larp_gpu::host" "40.0 fps, 25.0 ms/frame (1.0 ms preparing: copies 0.1 ms 0.2 MB; 0.4 ms on the GPU; 0.0 ms copying back 0.0 MB), 4000 draws/frame; dropped per frame: 0 without a host pipeline (0 being made), 0 indirect executions; the card about 90% busy"
    , landing 50 "3 flights, oldest first (the order they land in): submissions [501, 502, 503]"
    ]
  where
    landing s m = host s $ "landing at the removal: " <> m


-- | A flight's list line, all said at one time.
flightList :: Integer -> Integer -> Integer -> Integer -> [Text] -> ByteString
flightList sub n k count pipelines =
    host 50 $
        "landing at the removal, submission "
            <> tshow sub
            <> " (graphics queue, fence "
            <> tshow (9000 + sub)
            <> "), list "
            <> tshow n
            <> " ("
            <> tshow k
            <> " of "
            <> tshow count
            <> " as they run): pipelines {"
            <> T.intercalate ", " ["\"[" <> p <> "]\"" | p <- pipelines]
            <> "}"


-- | 501 (three lists), 502 (two, run out of index order), 503 (one, with
-- the most programs: a decoy for "the busiest is the stuck one").
flightLines :: [ByteString]
flightLines =
    [ flightList 501 0 1 3 ["compute " <> hexA, "layer: position copies"]
    , flightList 501 1 2 3 []
    , flightList 501 2 3 3 ["compute " <> hexA, "mesh " <> hexB <> ", pixel " <> hexC]
    , flightList 502 1 1 2 ["vertex " <> hexD <> ", pixel " <> hexC]
    , flightList 502 0 2 2 []
    , flightList 503 0 1 1 ["compute " <> hexD, "compute " <> hexE, "vertex " <> hexD <> ", pixel " <> hexC, "mesh " <> hexB <> ", pixel " <> hexC]
    ]


context :: Integer -> [ByteString]
context finished =
    [ host 51 $
        "device removal: the submitting thread was between submissions (3 submissions started and not finished), of 0 lists, for 3500.0 ms; pipelines: no creation running; submissions started 503 finished "
            <> tshow finished
            <> "; the last 1 things done, newest last:"
    , "  9000.0 ms before, thread 30: pipeline blobs: made [vertex 1234567890abcdef]"
    ]


failing :: Text -> [ByteString]
failing text =
    [ host 52 text'
    , "larp: host GPU failure: " <> encode text'
    ]
  where
    text' = text <> "; device removed: 0x887A0005; no debug layer messages (X=1, where it has one; Y has none)"


-- | Notes 0 (twice), 2, 3 and 5 of 6: in run order those are 501's
-- lists 0, 0, 2, 502's list 1 (it runs first) and 503's list 0.
noteText :: Text
noteText =
    "; list 0 of 6, of its 12: dispatch [compute "
        <> hexA
        <> "]; list 0 of 6, of its 12: dispatch [compute "
        <> hexA
        <> "]; list 2 of 6, of its 40: mesh [mesh "
        <> hexB
        <> "]; list 3 of 6, of its 7: draw [vertex "
        <> hexD
        <> "]; list 5 of 6, of its 3: dispatch [compute "
        <> hexE
        <> "]"


base :: [ByteString]
base = start <> flightLines <> context 500 <> failing "host GPU device removed after 3 submissions sent ahead of 6 lists"


withNotes :: Integer -> [ByteString]
withNotes finished = start <> flightLines <> context finished <> failing ("host GPU device removed after 3 submissions sent ahead of 6 lists" <> noteText)


-- | The one removal the lines say.
removalOf :: (HasCallStack) => [ByteString] -> Removal
removalOf lines' = case removalsOf lines' of
    [r] -> r
    rs -> error $ "expected one removal, got " <> show (length rs)


removalsOf :: [ByteString] -> [Removal]
removalsOf = mapMaybe (analyse 30) . finishScan . List.foldl' scanLine (startScan 30)


------------------------------------------------------------------------
-- The tests

stuckTests :: [TestTree]
stuckTests =
    [ testCase "the oldest unfinished by the counters, not the flight with the most programs" $ do
        let r = removalOf base
        stuckNumber r @?= Just (SubmissionNo 501, ByCounters)
        [(f.number.unSubmissionNo, f.standing) | f <- r.flights] @?= [(501, StuckHere), (502, Later), (503, Later)]
        [f.programs | f <- r.flights] @?= [3, 2, 5]
    , testCase "the counters move the stuck one: finished 501 makes it 502, 501 finished" $ do
        let r = removalOf $ start <> flightLines <> context 501 <> failing "host GPU device removed after 3 submissions sent ahead of 6 lists"
        stuckNumber r @?= Just (SubmissionNo 502, ByCounters)
        [f.standing | f <- r.flights] @?= [Finished, StuckHere, Later]
    , testCase "the stuck one's lists in run order, not index order" $ do
        let r = removalOf $ start <> flightLines <> context 501 <> failing "host GPU device removed after 3 submissions sent ahead of 6 lists"
        (map (\l -> (l.index, l.position)) . (.lists) <$> r.stuck) @?= Just [(1, Just 1), (0, Just 2)]
    , testCase "counters that name no flight said: the oldest said, and a warning" $ do
        let r = removalOf $ start <> flightLines <> context 400 <> failing "host GPU device removed after 3 submissions sent ahead of 6 lists"
        stuckNumber r @?= Just (SubmissionNo 501, OldestFlight)
        assertContains "the oldest unfinished is 401, which no flight line names" $ T.unlines r.warnings
    , testCase "no context: the oldest flight said" $
        stuckNumber (removalOf $ start <> flightLines <> failing "host GPU device removed after 3 submissions sent ahead of 6 lists")
            @?= Just (SubmissionNo 501, OldestFlight)
    , testCase "the programs it holds, each once, the most-bound first; the passes apart" $ do
        let r = removalOf base
        (map (\u -> (u.program.stage <> " " <> u.program.hash, u.lists)) . (.programs) <$> r.stuck)
            @?= Just [("compute " <> hexA, [0, 2]), ("mesh " <> hexB, [2]), ("pixel " <> hexC, [2])]
        (map (\p -> (p.pass, p.lists)) . (.passes) <$> r.stuck) @?= Just [("position copies", [0])]
    , testCase "programUses: a program in many pipelines of one list counts that list once" $
        programUses [(4, [Programs (prog "pixel" hexC :| []), Programs (prog "mesh" hexB :| [prog "pixel" hexC])]), (1, [Programs (prog "pixel" hexC :| [])])]
            @?= [ProgramUse (prog "pixel" hexC) [1, 4], ProgramUse (prog "mesh" hexB) [4]]
    , testCase "the submitting thread's own submission, when no flight was in the way" $ do
        let r =
                removalOf
                    [ host 50 $ "the submission at the removal, list 0 of 2: pipelines {\"[compute " <> hexA <> "]\"}"
                    , host 50 "the submission at the removal, list 1 of 2: pipelines {}"
                    , host 52 $ "host GPU device removed after a submission of 2 lists; list 1 of 2, of its 9: dispatch [compute " <> hexA <> "]; device removed: 0x887A0006"
                    ]
        ((\s -> (s.number, s.chosenBy, map (.index) s.lists)) <$> r.stuck) @?= Just (Nothing, SubmittingThread, [0, 1])
        (map (fmap (.last) . (.lastNoted)) . (.lists) <$> r.stuck) @?= Just [Nothing, Just ["dispatch [compute " <> hexA <> "]"]]
    ]
  where
    prog = Program
    stuckNumber r = (\s -> (,s.chosenBy) <$> s.number) =<< r.stuck


dedupeTests :: [TestTree]
dedupeTests =
    [ testCase "the failure and the loader's echo: two copies, one failure, notes not doubled" $ do
        let r = removalOf $ withNotes 500
        ((.copies) <$> r.failure) @?= Just 2
        ((.notes) <$> r.failure) @?= Just 5
        ((.what) <$> r.failure) @?= Just "host GPU device removed after 3 submissions sent ahead of 6 lists"
        ((.details) <$> r.failure) @?= Just ["no debug layer messages (X=1, where it has one; Y has none)"]
    , testCase "an echo alone is the failure, said once (control)" $ do
        let r = removalOf ["larp: host GPU failure: host GPU device removed after a submission of 1 lists; device removed: 0x887A0005"]
        ((.copies) <$> r.failure) @?= Just 1
        r.at @?= Nothing
    , testCase "a flight's list said by two reports counts once" $ do
        let again = host 50 $ "in the line at the removal, submission 501 (graphics queue, fence 9501), list 2 (3 of 3 as they run): pipelines {\"[compute " <> hexE <> "]\"}"
            r = removalOf $ start <> flightLines <> [again] <> context 500 <> failing "host GPU device removed after 3 submissions sent ahead of 6 lists"
        (length . (.lists) <$> r.stuck) @?= Just 3
        (map (.program.hash) . (.programs) <$> r.stuck) @?= Just [hexA, hexB, hexC]
    ]


noteTests :: [TestTree]
noteTests =
    [ testCase "on the stuck one's lists only, in order, the same command twice kept" $ do
        let r = removalOf $ withNotes 500
        (map (\l -> (l.index, (.last) <$> l.lastNoted, (.noted) <$> l.lastNoted)) . (.lists) <$> r.stuck)
            @?= Just
                [ (0, Just ["dispatch [compute " <> hexA <> "]", "dispatch [compute " <> hexA <> "]"], Just 12)
                , (1, Nothing, Nothing)
                , (2, Just ["mesh [mesh " <> hexB <> "]"], Just 40)
                ]
    , testCase "placed by run order: note 3 is 502's list 1, which runs first" $ do
        let r = removalOf $ withNotes 501
        (map (\l -> (l.index, (.last) <$> l.lastNoted)) . (.lists) <$> r.stuck)
            @?= Just [(1, Just ["draw [vertex " <> hexD <> "]"]), (0, Nothing)]
    , testCase "notes the flights do not add up to are not placed, and say so" $ do
        let r = removalOf $ start <> flightLines <> context 500 <> failing ("host GPU device removed after 3 submissions sent ahead of 7 lists" <> T.replace " of 6," " of 7," noteText)
        (all (null . (.lastNoted)) . (.lists) <$> r.stuck) @?= Just True
        assertContains "the failure names 7 lists, the flight lines 6" $ T.unlines r.warnings
    ]


beforeTests :: [TestTree]
beforeTests =
    [ testCase "the stop is the context's time less its ms; the frame line before" $ do
        let r = removalOf base
        ((.since) <$> r.submitting) @?= Just (stampAt 47 500000)
        ((.at) <$> r.frame) @?= Just (time 40)
        r.at @?= Just (time 52)
        r.line @?= 11
    , testCase "card times from the window before the stop, an older line left out" $ do
        let r = removalOf $ cardTimes 10 9.999 <> cardTimes 20 0.1 <> cardTimes 40 0.4 <> base
        ((.columns) <$> r.cardTimes) `lengthIs` 2
        (map (\z -> (z.name, z.values, z.change)) . (.zones) <$> r.cardTimes)
            @?= Just [("compute " <> hexA, [Just 0.1, Just 0.4], 0.3)]
        ((.from) <$> r.cardTimes) @?= Just (stampAt 17 500000)
    , testCase "a wider window takes the older line in (control)" $
        let rs = mapMaybe (analyse 60) $ finishScan $ List.foldl' scanLine (startScan 60) $ cardTimes 10 9.999 <> cardTimes 20 0.1 <> cardTimes 40 0.4 <> base
         in (fmap (length . (.columns)) . (.cardTimes) =<< head' rs) @?= Just 3
    , testCase "without a context the stop is the last frame line" $ do
        let r = removalOf $ cardTimes 40 0.4 <> cardTimes 41 0.5 <> start <> flightLines <> failing "host GPU device removed after 3 submissions sent ahead of 6 lists"
        r.submitting @?= Nothing
        ((.to) <$> r.cardTimes) @?= Just (time 40)
        (length . (.columns) <$> r.cardTimes) @?= Just 1
    , testCase "stall reports since the last frame line only" $ do
        let r = removalOf $ [stall 30 "no frame begun for 1 s (frame 1)"] <> start <> [stall 45 "no frame begun for 1 s (frame 2)", stallThread 45] <> flightLines <> context 500 <> failing "host GPU device removed after 3 submissions sent ahead of 6 lists"
        [(s.stall.why, s.threads) | s <- r.stalls] @?= [("no frame begun for 1 s (frame 2)", ["thread 7 \"larp-relay\": CardWait at 0x0 for 1000 ms"])]
    ]
  where
    cardTimes s v =
        [ traced (time s) "INFO" "larp_gpu::cardzones" $
            "the card's time by what ran (LARP_CARD_TIMES), per frame over 100 frames: graphics queue 20.00 ms in 4 kinds, compute queue 0.00 ms in 0 kinds, 0.0 marks not taken (list full); the heaviest as ms a frame (stretches a frame, the longest stretch in ms): compute "
                <> hexA
                <> " "
                <> T.pack (show (v :: Double))
                <> " (1.0, 0.100); the draws of all pipelines by their last stage's program (the pixel program where there is one), the heaviest thirty of 1 as ms a frame: pixel "
                <> hexC
                <> " 0.100"
        ]
    stall s why = traced (time s) "WARN" "larp_gpu::stall" $ "stall: " <> why <> "; the submitting thread is between submissions (of 0 lists) for 1000.0 ms"
    stallThread s = traced (time s) "WARN" "larp_gpu::stall" "  stall: thread 7 \"larp-relay\": CardWait at 0x0 for 1000 ms"
    lengthIs got n = fmap length got @?= Just n
    head' = \case
        x : _ -> Just x
        [] -> Nothing


burstTests :: [TestTree]
burstTests =
    [ testCase "unfinished flights after a long wait, then frames again: no removal" $
        removalsOf
            ( start
                <> [traced (time 50) "WARN" "larp_gpu::host" "unfinished: 1 flights, oldest first (the order they land in): submissions [501]"]
                <> take 1 start
            )
            `countIs` 0
    , testCase "a frame line between two removals makes two (two runs in one file)" $
        removalsOf (base <> base) `countIs` 2
    , testCase "the context alone is a removal (a log cut short)" $ do
        let rs = removalsOf $ start <> flightLines <> context 500
        rs `countIs` 1
        map (.failure) rs @?= [Nothing]
    , testCase "no removal lines: none" $ removalsOf start `countIs` 0
    ]
  where
    countIs rs n = length rs @?= n


------------------------------------------------------------------------
-- Generators

-- | Lines of a burst, from a small pool so that repeats happen.
saidGen :: Gen Said
saidGen = Said <$> Gen.integral (Range.linear 1 100) <*> Gen.element pool
  where
    pool =
        mapMaybe parseLine $
            flightLines
                <> failing "host GPU device removed after 3 submissions sent ahead of 6 lists"
                <> failing "host GPU device removed after a submission of 2 lists"
                <> context 500
                <> [ host 50 "landing at the removal, submission 501, list 0 command: dispatch 1x1x1"
                   , host 50 "device removal: the process ends in 6 s, after the fault report"
                   ]


encode :: Text -> ByteString
encode = TE.encodeUtf8


tshow :: (Show a) => a -> Text
tshow = T.pack . show
