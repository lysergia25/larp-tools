{- | The play-log line parsers, one message kind at a time, on lines in
larp's own formats (@crates/larp-gpu/src/host.rs@, @cardzones.rs@,
@stall.rs@) with invented values; each kind beside a line that must not
read as it. Properties say lines from generated values and read them
back.
-}
module LarpTools.PlayLog.LineTest
    ( tests
    , traced
    , stampAt
    ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Scientific (FPFormat (..), Scientific, formatScientific, scientific)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian, picosecondsToDiffTime)
import Hedgehog (Gen, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.PlayLog.Line
    ( CardMemory (..)
    , CardState (..)
    , CardTimes (..)
    , Cause (..)
    , Context (..)
    , Event (..)
    , Failure (..)
    , FlightList (..)
    , FrameFigures (..)
    , Note (..)
    , Phase (..)
    , Pipeline (..)
    , Program (..)
    , RemovalList (..)
    , Saying (..)
    , StallHead (..)
    , SubmissionNo (..)
    , Zone (..)
    , parseCardTimes
    , parseLine
    , parsePipeline
    , parseStamp
    , stripAnsi
    )


tests :: TestTree
tests =
    testGroup
        "PlayLog.Line"
        [ testGroup "the line" lineTests
        , testGroup "frames, memory, card times, stalls" figureTests
        , testGroup "flights" flightTests
        , testGroup "the context and the failure" removalTests
        , testProperty "a flight's list said from its values reads back to them" $ property $ do
            (saying, list) <- forAll $ (,) <$> Gen.enumBounded <*> flightLists
            parseLine (traced t0 "ERROR" "larp_gpu::host" $ sayFlightList saying list) === Just (FlightListSaid t0 saying list)
        , testProperty "card-times zones said read back, names with colons, commas and semicolons" $ property $ do
            zones <- forAll $ Gen.list (Range.linear 0 8) zoneGen
            let said = T.intercalate "; " [z.name <> " " <> fixed3 z.msPerFrame <> " (" <> fixed1 z.stretches <> ", " <> fixed3 z.longestMs <> ")" | z <- zones]
                message = "200 frames: graphics queue 20.00 ms in 4 kinds, compute queue 0.00 ms in 0 kinds, 0.0 marks not taken (list full); the heaviest as ms a frame (stretches a frame, the longest stretch in ms): " <> said <> "; the draws of all pipelines by their last stage's program (the pixel program where there is one), the heaviest thirty of 9 as ms a frame: pixel 0000000000000001 0.100"
            ((.zones) <$> parseCardTimes message) === Just zones
        ]


-- | A tracing line, as larp writes it without colours.
traced :: UTCTime -> Text -> Text -> Text -> ByteString
traced at level target message = TE.encodeUtf8 $ stampText at <> " " <> T.justifyRight 5 ' ' level <> " " <> target <> ": " <> message


-- | 2026-01-02 at 03:04:SS.micro.
stampAt :: Integer -> Integer -> UTCTime
stampAt secs micros = UTCTime (fromGregorian 2026 1 2) (picosecondsToDiffTime $ ((3 * 3600 + 4 * 60 + secs) * 1_000_000 + micros) * 1_000_000)


stampText :: UTCTime -> Text
stampText t =
    let picos = round (toRational (utctDayTime t) * 1_000_000_000_000) :: Integer
        (secs, sub) = picos `divMod` 1_000_000_000_000
        two n = T.justifyRight 2 '0' $ T.pack $ show n
     in "2026-01-02T" <> two (secs `div` 3600) <> ":" <> two (secs `mod` 3600 `div` 60) <> ":" <> two (secs `mod` 60) <> "." <> T.justifyRight 6 '0' (T.pack $ show $ sub `div` 1_000_000) <> "Z"


t0 :: UTCTime
t0 = stampAt 5 123456


host :: Text -> ByteString
host = traced t0 "ERROR" "larp_gpu::host"


info :: Text -> Text -> ByteString
info = traced t0 "INFO"


lineTests :: [TestTree]
lineTests =
    [ testCase "colour codes are stripped" $
        stripAnsi "\ESC[2m2026-01-02T03:04:05.123456Z\ESC[0m \ESC[31mERROR\ESC[0m \ESC[2mlarp_gpu::host\ESC[0m\ESC[2m:\ESC[0m x"
            @?= "2026-01-02T03:04:05.123456Z ERROR larp_gpu::host: x"
    , testCase "a line without escapes is kept (control)" $ stripAnsi "plain [0m" @?= "plain [0m"
    , testCase "a coloured line reads as the plain one" $
        parseLine "\ESC[2m2026-01-02T03:04:05.123456Z\ESC[0m \ESC[32m INFO\ESC[0m \ESC[2mlarp_gpu::host\ESC[0m\ESC[2m:\ESC[0m   card memory, the system's count: the card's own in use 1 MB of a budget of 2 MB, the PC's shared with the card in use 3 MB of 4 MB"
            @?= Just (CardMemorySaid $ CardMemory 1 2 3 4)
    , testCase "times to the microsecond" $ do
        parseStamp "2026-01-02T03:04:05.123456Z" @?= Just t0
        parseStamp "2026-01-02T03:04:05Z" @?= Just (stampAt 5 0)
    , testCase "not a time: no Z, a month 13, a letter" $
        mapM_ (\raw -> parseStamp raw @?= Nothing) ["2026-01-02T03:04:05.1", "2026-13-02T03:04:05.1Z", "2026-01-02T0x:04:05.1Z"]
    , testCase "a carriage return at the end is dropped" $
        parseLine (info "larp_gpu::host" "  card memory, the system's count: the card's own in use 1 MB of a budget of 2 MB, the PC's shared with the card in use 3 MB of 4 MB" <> "\r")
            @?= Just (CardMemorySaid $ CardMemory 1 2 3 4)
    , testCase "a removal's trail lines, stacks and the exit line are no events" $
        mapM_
            (\raw -> parseLine raw @?= Nothing)
            [ "  684440.2 ms before, thread 780: pipeline blobs: created [mesh 0000000000000001, pixel 0000000000000002] from its blob in 2.2 ms"
            , "larp: stacks of 130 threads"
            , "    #0  ntdll.dll+0xea94"
            , "[larp exited with code -2005270523] "
            , info "larp_gpu::host" "the copy queue per frame: copies sent (MB) of the fed graphics heap 400.0 (25.00)"
            ]
    ]


figureTests :: [TestTree]
figureTests =
    [ testCase "the frame line" $
        parseLine (info "larp_gpu::host" "37.8 fps, 26.5 ms/frame (1.9 ms preparing: copies 0.1 ms 0.3 MB; 0.5 ms on the GPU; 0.0 ms copying back 0.0 MB), 4977 draws/frame; dropped per frame: 0 without a host pipeline (0 being made), 0 indirect executions; the card about 99% busy")
            @?= Just (FrameSaid t0 FrameFigures {fps = 37.8, msPerFrame = 26.5, draws = 4977, busyPercent = Just 99})
    , testCase "the frame line without a card clock" $
        parseLine (info "larp_gpu::host" "10.0 fps, 100.0 ms/frame (1.0 ms preparing: copies 0.0 ms 0.0 MB; 0.0 ms on the GPU; 0.0 ms copying back 0.0 MB), 2 draws/frame; dropped per frame: 0 without a host pipeline (0 being made), 0 indirect executions; the card's busy share unknown (no card clock)")
            @?= Just (FrameSaid t0 FrameFigures {fps = 10, msPerFrame = 100, draws = 2, busyPercent = Nothing})
    , testCase "a line that names fps elsewhere is no frame line" $
        parseLine (info "larp_gpu::sessionwatch" "session watch (LARP_SESSION_WATCH=0 for none): minute 72: in the world 36.0 fps with 0.3 ms a frame") @?= Nothing
    , testCase "card times: the totals and the heaviest, up to the draws' list" $
        parseLine (info "larp_gpu::cardzones" "the card's time by what ran (LARP_CARD_TIMES), per frame over 191 frames: graphics queue 23.89 ms in 1101 kinds, compute queue 0.50 ms in 3 kinds, 0.0 marks not taken (list full); the heaviest as ms a frame (stretches a frame, the longest stretch in ms): between lists 2.481 (165.8, 6.398); compute 0000000000000001 1.293 (10.4, 0.301); between lists: a list the queue had and not begun, after list start, before a draw or dispatch 0.801 (80.9, 0.561); the draws of all pipelines by their last stage's program (the pixel program where there is one), the heaviest thirty of 450 as ms a frame: pixel 0000000000000002 0.306")
            @?= Just
                ( CardTimesSaid t0 $
                    CardTimes
                        { frames = 191
                        , graphicsMs = 23.89
                        , computeMs = 0.5
                        , zones =
                            [ Zone "between lists" 2.481 165.8 6.398
                            , Zone "compute 0000000000000001" 1.293 10.4 0.301
                            , Zone "between lists: a list the queue had and not begun, after list start, before a draw or dispatch" 0.801 80.9 0.561
                            ]
                        }
                )
    , testCase "a stall report's head, split outside brackets, and a thread line" $ do
        parseLine (traced t0 "WARN" "larp_gpu::stall" "stall: no frame begun for 3 s (frame 30067); the submitting thread is between submissions (of 0 lists) for 3065.1 ms; reads in place 0 (first [a; b])")
            @?= Just (StallSaid t0 $ StallHead "no frame begun for 3 s (frame 30067)" ["the submitting thread is between submissions (of 0 lists) for 3065.1 ms", "reads in place 0 (first [a; b])"])
        parseLine (traced t0 "WARN" "larp_gpu::stall" "  stall: thread 852 \"larp-relay\": CardWait at 0x0 for 3109 ms")
            @?= Just (StallThreadSaid "thread 852 \"larp-relay\": CardWait at 0x0 for 3109 ms")
    ]


flightTests :: [TestTree]
flightTests =
    [ testCase "the flights, oldest first, by each report's words" $ do
        parseLine (host "landing at the removal: 2 flights, oldest first (the order they land in): submissions [11, 12]")
            @?= Just (FlightsSaid t0 Landing [SubmissionNo 11, SubmissionNo 12])
        parseLine (host "in the line at the removal: 1 flights, oldest first (the order they land in): submissions [13]")
            @?= Just (FlightsSaid t0 InTheLine [SubmissionNo 13])
        parseLine (traced t0 "WARN" "larp_gpu::host" "unfinished: 1 flights, oldest first (the order they land in): submissions [14]")
            @?= Just (FlightsSaid t0 Unfinished [SubmissionNo 14])
    , testCase "a flights line whose count does not match its numbers is no event" $
        parseLine (host "landing at the removal: 3 flights, oldest first (the order they land in): submissions [11, 12]") @?= Nothing
    , testCase "a flight's list, with and without commands noted" $ do
        parseLine (host "landing at the removal, submission 11 (graphics queue, fence 70), list 7 (8 of 32 as they run): pipelines {\"[compute 0000000000000001]\", \"[mesh 0000000000000002, pixel 0000000000000003]\", \"[layer: position copies]\"}")
            @?= Just
                ( FlightListSaid t0 Landing $
                    FlightList
                        { submission = SubmissionNo 11
                        , queue = "graphics"
                        , fence = 70
                        , index = 7
                        , position = 8
                        , count = 32
                        , commandsNoted = Nothing
                        , pipelines = [Programs (Program "compute" "0000000000000001" :| []), Programs (Program "mesh" "0000000000000002" :| [Program "pixel" "0000000000000003"]), LayerPass "position copies"]
                        }
                )
        parseLine (host "landing at the removal, submission 11 (compute queue, fence 70), list 0 (1 of 1 as they run): 5 commands noted, pipelines {}")
            @?= Just (FlightListSaid t0 Landing FlightList {submission = SubmissionNo 11, queue = "compute", fence = 70, index = 0, position = 1, count = 1, commandsNoted = Just 5, pipelines = []})
    , testCase "a flight's noted command" $
        parseLine (host "landing at the removal, submission 11, list 3 command: dispatch 4x1x1 [compute 0000000000000001]")
            @?= Just (FlightCommandSaid Landing (SubmissionNo 11) 3 "dispatch 4x1x1 [compute 0000000000000001]")
    , testCase "the submission at the removal's lists" $
        parseLine (host "the submission at the removal, list 2 of 9: pipelines {\"[vertex 0000000000000004, pixel 0000000000000005]\"}")
            @?= Just (RemovalListSaid t0 $ RemovalList 2 9 [Programs (Program "vertex" "0000000000000004" :| [Program "pixel" "0000000000000005"])])
    , testCase "pipeline names: programs, passes, and other shapes kept as said" $ do
        parsePipeline "[layer: host ray-tracing builds]" @?= LayerPass "host ray-tracing builds"
        parsePipeline "[compute 00000000000000AB]" @?= OtherPipeline "[compute 00000000000000AB]"
        parsePipeline "[compute 000000000000001]" @?= OtherPipeline "[compute 000000000000001]"
        parsePipeline "something" @?= OtherPipeline "something"
    , testCase "quoted names with escapes" $
        parseLine (host "the submission at the removal, list 0 of 1: pipelines {\"[a \\\"b\\\" \\\\c]\"}")
            @?= Just (RemovalListSaid t0 $ RemovalList 0 1 [OtherPipeline "[a \"b\" \\c]"])
    ]


removalTests :: [TestTree]
removalTests =
    [ testCase "the context: phase, what ran, the time, the counters" $ do
        context "between submissions (10 submissions started and not finished), of 0 lists, for 16092.2 ms; pipelines: no creation running; objects let go at once 4 and after a running submission 3; submissions started 1534988 finished 1534978; the last 96 things done, newest last:"
            @?= Just (Context BetweenSubmissions (OpenSubmissions 10) 0 16092.2 (Just 1534988) (Just 1534978))
        context "waiting for the card to run a submission, of 12 lists, for 2.0 ms; submissions started 5 finished 4"
            @?= Just (Context WaitingForCard CardNotSaid 12 2 (Just 5) (Just 4))
        context "preparing a submission (nothing of ours was running on the card), of 3 lists, for 0.5 ms; the last 0 things done, newest last:"
            @?= Just (Context PreparingSubmission NothingRunning 3 0.5 Nothing Nothing)
        context "copying back what a submission wrote (nothing of ours was running on the card), of 1 lists, for 9.0 ms"
            @?= Just (Context CopyingBack NothingRunning 1 9 Nothing Nothing)
    , testCase "another device removal line is a remark" $
        parseLine (host "device removal: the line of flights sent ahead was held by another thread; its flights are not said")
            @?= Just (RemarkSaid t0 "the line of flights sent ahead was held by another thread; its flights are not said")
    , testCase "the failure: what, reason, HRESULT, details whole in brackets, notes" $
        failure
            "host GPU device removed after 2 submissions sent ahead of 5 lists; no device-removed data from this D3D12; list 0 of 5, of its 88: indirect [vertex 0000000000000001, pixel 0000000000000002]; list 4 of 5, of its 2: dispatch [compute 0000000000000003]; device removed: 0x887A0005; no debug layer messages (A=1, where B; C has none)"
            @?= Just
                ( "host GPU device removed after 2 submissions sent ahead of 5 lists"
                , AheadOf 2 5
                , "0x887A0005"
                , Just "0x887A0005"
                , ["no device-removed data from this D3D12", "no debug layer messages (A=1, where B; C has none)"]
                , [Note 0 5 88 "indirect [vertex 0000000000000001, pixel 0000000000000002]", Note 4 5 2 "dispatch [compute 0000000000000003]"]
                )
    , testCase "a note keeps a '; ' of its own, up to the next note" $
        ((.notes) <$> failureOf "host GPU device removed after a submission of 2 lists; list 0 of 2, of its 3: draw state [a; b]; list 1 of 2, of its 1: copy; device removed: 0x887A0006")
            @?= Just [Note 0 2 3 "draw state [a; b]", Note 1 2 1 "copy"]
    , testCase "the failure's cause: after a submission, or another" $ do
        ((.cause) <$> failureOf "host GPU device removed after a submission of 7 lists; device removed: 0x887A0006") @?= Just (AfterSubmission 7)
        ((.cause) <$> failureOf "host GPU device removed while a copy waited for the card; device removed: 0x887A0007 The GPU will not respond") @?= Just OtherCause
        ((.hresult) <$> failureOf "x; device removed: 0x887A0007 The GPU will not respond") @?= Just (Just "0x887A0007")
        ((.hresult) <$> failureOf "x; device removed: E_FAIL") @?= Just Nothing
    , testCase "the loader's echo is the same failure" $ do
        let text = "host GPU device removed after a submission of 1 lists; device removed: 0x887A0005"
        (failureText <$> parseLine ("larp: host GPU failure: " <> TE.encodeUtf8 text)) @?= Just (Just text)
    , testCase "only an error line is the failure; a warning saying the same is not" $ do
        let message = "host GPU device removed after a submission of 1 lists; device removed: 0x887A0005"
        (failureText <$> parseLine (host message)) @?= Just (Just message)
        parseLine (traced t0 "WARN" "larp_gpu::host" message) @?= Nothing
        parseLine (info "larp_gpu::host" message) @?= Nothing
    , testCase "an error without a removed device is no failure" $
        parseLine (host "host pipeline: refused; debug layer: E_INVALIDARG") @?= Nothing
    ]
  where
    context message = case parseLine (host $ "device removal: the submitting thread was " <> message) of
        Just (ContextSaid _ c) -> Just c
        _ -> Nothing
    failureOf message = case parseLine (host message) of
        Just (FailureSaid _ f) -> Just f
        _ -> Nothing
    failure message = (\f -> (f.what, f.cause, f.reason, f.hresult, f.details, f.notes)) <$> failureOf message
    failureText = \case
        FailureSaid _ f -> Just f.text
        FailureEchoed f -> Just f.text
        _ -> Nothing


------------------------------------------------------------------------
-- Generators and sayers

-- | A flight's list line's message, as @say_flights@ words it.
sayFlightList :: Saying -> FlightList -> Text
sayFlightList saying l =
    sayingWords saying
        <> ", submission "
        <> tshow l.submission.unSubmissionNo
        <> " ("
        <> l.queue
        <> " queue, fence "
        <> tshow l.fence
        <> "), list "
        <> tshow l.index
        <> " ("
        <> tshow l.position
        <> " of "
        <> tshow l.count
        <> " as they run): "
        <> maybe "" (\c -> tshow c <> " commands noted, ") l.commandsNoted
        <> "pipelines {"
        <> T.intercalate ", " (map (quote . pipelineName) l.pipelines)
        <> "}"
  where
    quote name = "\"" <> T.replace "\"" "\\\"" (T.replace "\\" "\\\\" name) <> "\""
    pipelineName = \case
        Programs ps -> "[" <> T.intercalate ", " [p.stage <> " " <> p.hash | p <- toListNE ps] <> "]"
        LayerPass pass -> "[layer: " <> pass <> "]"
        OtherPipeline name -> name
    toListNE (p :| ps) = p : ps


sayingWords :: Saying -> Text
sayingWords = \case
    Landing -> "landing at the removal"
    InTheLine -> "in the line at the removal"
    Unfinished -> "unfinished"


flightLists :: Gen FlightList
flightLists = do
    count <- Gen.integral $ Range.linear 1 40
    position <- Gen.integral $ Range.linear 1 count
    FlightList . SubmissionNo
        <$> Gen.integral (Range.linear 0 10_000_000)
        <*> Gen.element ["graphics", "compute"]
        <*> Gen.integral (Range.linear 0 10_000_000)
        <*> Gen.integral (Range.linear 0 (count - 1))
        <*> pure position
        <*> pure count
        <*> Gen.maybe (Gen.integral $ Range.linear 0 5000)
        <*> Gen.list (Range.linear 0 6) pipelineGen


pipelineGen :: Gen Pipeline
pipelineGen =
    Gen.frequency
        [ (6, Programs <$> Gen.nonEmpty (Range.linear 1 3) (Program <$> Gen.element ["compute", "vertex", "pixel", "mesh"] <*> hexGen))
        , (1, LayerPass <$> Gen.element ["position copies", "host ray-tracing builds"])
        , (1, OtherPipeline <$> Gen.element ["[odd \"one\"]", "plain", "[a\\b]"])
        ]


hexGen :: Gen Text
hexGen = Gen.text (Range.singleton 16) (Gen.element ("0123456789abcdef" :: String))


-- | A zone with a name larp might give and values as it prints them.
zoneGen :: Gen Zone
zoneGen =
    Zone . T.unwords
        <$> Gen.list (Range.linear 1 6) (Gen.element ["between", "lists:", "a", "list,", "layer:", "after", "x;", "compute", "0000000000000001", "+", "draws:"])
        <*> thousandths
        <*> (scientific <$> Gen.integral (Range.linear 0 99999) <*> pure (-1))
        <*> thousandths
  where
    thousandths = scientific <$> Gen.integral (Range.linear 0 999999) <*> pure (-3)


fixed1, fixed3 :: Scientific -> Text
fixed1 = T.pack . formatScientific Fixed (Just 1)
fixed3 = T.pack . formatScientific Fixed (Just 3)


tshow :: (Show a) => a -> Text
tshow = T.pack . show
