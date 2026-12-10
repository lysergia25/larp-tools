{- | One line of larp's @play.log@ as the event it says, for the lines the
removal report reads. The wording is larp's own (@crates/larp-gpu/src@:
@host.rs@ prints the frame line, the card memory line, the flights, the
removal's context and the failure; @cardzones.rs@ the card's times;
@stall.rs@ the stall reports; the loader echoes the failure as
@larp: host GPU failure: ...@). Any other line is no event.

A line is @TIME LEVEL TARGET: MESSAGE@ (tracing's format, ANSI colour
codes removed first), or a line without a time (a continuation, the
loader's echo). Lines are read as bytes and decoded (UTF-8, bad bytes
replaced) only when their message is one of these.
-}
module LarpTools.PlayLog.Line
    ( -- * Events
      Event (..)
    , Saying (..)
    , SubmissionNo (..)
    , FlightList (..)
    , RemovalList (..)
    , Pipeline (..)
    , Program (..)
    , FrameFigures (..)
    , CardMemory (..)
    , CardTimes (..)
    , Zone (..)
    , StallHead (..)
    , Context (..)
    , Phase (..)
    , CardState (..)
    , Failure (..)
    , Cause (..)
    , Note (..)

      -- * Reading
    , parseLine
    , stripAnsi
    , parseStamp

      -- * The message parsers, for tests
    , parseFrame
    , parseCardMemory
    , parseCardTimes
    , parseStall
    , parseFlights
    , parseFlightList
    , parseFlightCommand
    , parseRemovalList
    , parseContext
    , parseFailure
    , parsePipelines
    , parsePipeline
    ) where

import Control.Applicative (many, (<|>))
import Control.DeepSeq (NFData)
import Control.Monad (guard)
import Data.Aeson (ToJSON (..), object, (.=))
import Data.ByteString (ByteString)
import Data.Char (isDigit, isHexDigit, isLower)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (fromMaybe, isJust)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorianValid, picosecondsToDiffTime)
import Data.Word (Word8)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.PlayLog.Json (recordJson, wordJson)
import LarpTools.PlayLog.Parse (P, decimal, lit, natural, optionalP, parseAll, quotedString, rest, runP, takeWhileP, till)


-- | What one line says.
data Event
    = -- | The frame-rate line (every 5 s while frames are made).
      FrameSaid UTCTime FrameFigures
    | -- | The card memory line that follows a frame line.
      CardMemorySaid CardMemory
    | -- | The card's time by what ran (with @LARP_CARD_TIMES@), with the
      -- frame line.
      CardTimesSaid UTCTime CardTimes
    | -- | A stall report's first line, or the line before the stacks.
      StallSaid UTCTime StallHead
    | -- | A stall report's line about one thread or queue, as said.
      StallThreadSaid Text
    | -- | The numbers of the flights (submissions sent ahead), oldest first.
      FlightsSaid UTCTime Saying [SubmissionNo]
    | -- | One list of a flight, with its pipelines.
      FlightListSaid UTCTime Saying FlightList
    | -- | A command a flight's list noted (diagnostics builds).
      FlightCommandSaid Saying SubmissionNo Natural Text
    | -- | One list of the submission the submitting thread sent last.
      RemovalListSaid UTCTime RemovalList
    | -- | What the submitting thread was doing when the device went.
      ContextSaid UTCTime Context
    | -- | Another @device removal:@ line, as said.
      RemarkSaid UTCTime Text
    | -- | The failure that ends the run, said as an error.
      FailureSaid UTCTime Failure
    | -- | The same failure, echoed by the loader (@larp: host GPU failure:@).
      FailureEchoed Failure
    deriving stock (Generic, Eq, Show)


-- | Which of larp's reports lists flights.
data Saying
    = -- | @landing at the removal@: the flights the lander held.
      Landing
    | -- | @in the line at the removal@: the flights still in the line.
      InTheLine
    | -- | @unfinished@: a wait for the card that did not end (diagnostics).
      Unfinished
    deriving stock (Generic, Eq, Ord, Show, Enum, Bounded)


-- | A host submission's number (larp counts them from the start).
newtype SubmissionNo = SubmissionNo {unSubmissionNo :: Natural}
    deriving stock (Generic, Eq, Ord, Show)


-- | One list of a flight, as the flight lines say it.
data FlightList = FlightList
    { submission :: SubmissionNo
    , queue :: Text
    -- ^ The host queue's name (@graphics@, @compute@).
    , fence :: Natural
    , index :: Natural
    -- ^ The list's index in the submission.
    , position :: Natural
    -- ^ Its place as the lists run, from 1.
    , count :: Natural
    -- ^ How many lists the submission runs.
    , commandsNoted :: Maybe Natural
    -- ^ In a diagnostics build: the commands it noted.
    , pipelines :: [Pipeline]
    }
    deriving stock (Generic, Eq, Show)


-- | One list of the submission at the removal (the submitting thread's
-- own, when no flight was in the way).
data RemovalList = RemovalList
    { index :: Natural
    , count :: Natural
    , pipelines :: [Pipeline]
    }
    deriving stock (Generic, Eq, Show)


-- | A pipeline a list binds, by its name.
data Pipeline
    = -- | The title's programs, one per stage (@[mesh H, pixel H]@).
      Programs (NonEmpty Program)
    | -- | One of the layer's own passes (@[layer: position copies]@).
      LayerPass Text
    | -- | A name of another shape, as said.
      OtherPipeline Text
    deriving stock (Generic, Eq, Ord, Show)


-- | One stage's program: the stage's name and the program's hash.
data Program = Program
    { stage :: Text
    , hash :: Text
    -- ^ 16 lowercase hex digits.
    }
    deriving stock (Generic, Eq, Ord, Show)


-- | The frame line's figures, per frame since the line before.
data FrameFigures = FrameFigures
    { fps :: Scientific
    , msPerFrame :: Scientific
    , draws :: Scientific
    , busyPercent :: Maybe Scientific
    -- ^ The card's busy share; 'Nothing' when larp had no card clock.
    }
    deriving stock (Generic, Eq, Show)


-- | The system's count of card memory, in MB.
data CardMemory = CardMemory
    { ownInUse :: Natural
    , ownBudget :: Natural
    , sharedInUse :: Natural
    , sharedTotal :: Natural
    }
    deriving stock (Generic, Eq, Show)


-- | One card-times line: ms a frame by what ran.
data CardTimes = CardTimes
    { frames :: Natural
    , graphicsMs :: Scientific
    -- ^ The graphics queue's total.
    , computeMs :: Scientific
    , zones :: [Zone]
    -- ^ The heaviest, as said (at most forty, heaviest first).
    }
    deriving stock (Generic, Eq, Show)


-- | What ran, as ms a frame.
data Zone = Zone
    { name :: Text
    , msPerFrame :: Scientific
    , stretches :: Scientific
    -- ^ Stretches a frame.
    , longestMs :: Scientific
    }
    deriving stock (Generic, Eq, Show)


-- | A stall report's first line, split at its @; @.
data StallHead = StallHead
    { why :: Text
    -- ^ @no frame begun for 3 s (frame 30067)@, @still no frame@.
    , details :: [Text]
    -- ^ The rest, in order: what the submitting thread is doing, the
    -- waits, the locks.
    }
    deriving stock (Generic, Eq, Show)


-- | The removal's context line (@device removal: the submitting thread
-- was ...@).
data Context = Context
    { phase :: Phase
    , card :: CardState
    , lists :: Natural
    -- ^ The lists of the submission the phase is about.
    , forMs :: Scientific
    -- ^ How long the submitting thread had been in that phase.
    , started :: Maybe Natural
    -- ^ Submissions started so far.
    , finished :: Maybe Natural
    -- ^ The newest submission finished.
    }
    deriving stock (Generic, Eq, Show)


-- | What the submitting thread was doing.
data Phase
    = BetweenSubmissions
    | PreparingSubmission
    | WaitingForCard
    | CopyingBack
    deriving stock (Generic, Eq, Show, Enum, Bounded)


-- | What the context says ran on the card.
data CardState
    = -- | Said by the phase (waiting for the card).
      CardNotSaid
    | NothingRunning
    | -- | Submissions started and not finished.
      OpenSubmissions Natural
    deriving stock (Generic, Eq, Show)


-- | The failure line: what failed, the removal's reason, the rest.
data Failure = Failure
    { text :: Text
    -- ^ As said, whole: the loader's echo says the same.
    , what :: Text
    -- ^ The first part (@host GPU device removed after ...@).
    , cause :: Cause
    , reason :: Text
    -- ^ After @device removed: @ (@0x887A0005@).
    , hresult :: Maybe Text
    -- ^ The reason's @0x@ and eight hex digits, if it starts so.
    , details :: [Text]
    -- ^ The other parts, in order (device-removed data, the debug layer).
    , notes :: [Note]
    -- ^ The last commands each list noted (@LARP_D3D12_DRED@).
    }
    deriving stock (Generic, Eq, Show)


-- | Where the failure was found.
data Cause
    = -- | Landing flights: so many submissions of so many lists in all.
      AheadOf Natural Natural
    | -- | After the submitting thread's own submission of so many lists.
      AfterSubmission Natural
    | OtherCause
    deriving stock (Generic, Eq, Show)


-- | One of the last commands a list noted, as the failure says it: list
-- @list@ of @lists@ (counted over every list the failure names, in run
-- order), which noted @noted@ commands in all.
data Note = Note
    { list :: Natural
    , lists :: Natural
    , noted :: Natural
    , command :: Text
    }
    deriving stock (Generic, Eq, Show)


------------------------------------------------------------------------
-- Lines

-- | The event a raw line (bytes, without its newline) says, if any.
parseLine :: ByteString -> Maybe Event
parseLine raw
    | Just echoed <- BS.stripPrefix "larp: host GPU failure: " line = FailureEchoed <$> parseFailure (decode echoed)
    | otherwise = tracingLine line >>= \(stamp, level, message) -> messageEvent (parseStamp stamp) level message
  where
    line = stripAnsi $ maybe raw fst $ BS.unsnoc raw >>= \(front, lastByte) -> if lastByte == 13 then Just (front, lastByte) else Nothing


-- | The event a tracing line's message says, given its time and level.
messageEvent :: Maybe UTCTime -> ByteString -> ByteString -> Maybe Event
messageEvent at level message
    | "  stall: " `BS.isPrefixOf` message = Just $ StallThreadSaid $ T.drop 9 $ decode message
    | Just m <- BS.stripPrefix "stall: " message = timed $ \t -> Just $ StallSaid t $ parseStall $ decode m
    | Just m <- BS.stripPrefix "  card memory, the system's count: " message = CardMemorySaid <$> parseCardMemory (decode m)
    | Just m <- BS.stripPrefix "the card's time by what ran (LARP_CARD_TIMES), per frame over " message =
        timed $ \t -> CardTimesSaid t <$> parseCardTimes (decode m)
    | Just m <- BS.stripPrefix "device removal: " message =
        timed $ \t -> Just $ maybe (RemarkSaid t $ decode m) (ContextSaid t) $ parseContext $ decode m
    | Just m <- BS.stripPrefix "the submission at the removal, " message = timed $ \t -> RemovalListSaid t <$> parseRemovalList (decode m)
    | Just (saying, m) <- sayingOf message = timed $ \t -> flightEvent t saying $ decode m
    | level == "ERROR", "; device removed: " `BS.isInfixOf` message = timed $ \t -> FailureSaid t <$> parseFailure (decode message)
    | startsWithDigit, " fps, " `BS.isInfixOf` BS.take 24 message = timed $ \t -> FrameSaid t <$> parseFrame (decode message)
    | otherwise = Nothing
  where
    timed f = at >>= f
    startsWithDigit = maybe False (isDigit . fst) $ BC.uncons message
    flightEvent t saying m =
        (FlightsSaid t saying <$> parseFlights m)
            <|> (FlightListSaid t saying <$> parseFlightList m)
            <|> ((\(s, n, c) -> FlightCommandSaid saying s n c) <$> parseFlightCommand m)


-- | The words that start a flights line, and what follows them.
sayingOf :: ByteString -> Maybe (Saying, ByteString)
sayingOf message =
    case [(s, m) | (s, word) <- [(Landing, "landing at the removal"), (InTheLine, "in the line at the removal"), (Unfinished, "unfinished")], Just m <- [BS.stripPrefix word message]] of
        (s, m) : _ | ": " `BS.isPrefixOf` m || ", submission " `BS.isPrefixOf` m -> Just (s, m)
        _ -> Nothing


-- | Split a tracing line into its time, its level and its message.
tracingLine :: ByteString -> Maybe (ByteString, ByteString, ByteString)
tracingLine line = do
    let (stamp, afterStamp) = BC.break (== ' ') line
    guard $ BS.length stamp >= 20 && BC.last stamp == 'Z' && BC.isPrefixOf "20" stamp
    let (level, afterLevel) = BC.break (== ' ') $ BC.dropWhile (== ' ') afterStamp
        (_, afterTarget) = BS.breakSubstring ": " afterLevel
    guard $ not (BS.null level) && not (BS.null afterTarget)
    pure (stamp, level, BS.drop 2 afterTarget)


-- | Remove ANSI escape sequences (colours: ESC, @[@, parameters, a final
-- letter).
stripAnsi :: ByteString -> ByteString
stripAnsi line
    | BS.elem 27 line = BS.concat $ go line
    | otherwise = line
  where
    go bytes = case BS.break (== 27) bytes of
        (before, after) | BS.null after -> [before]
        (before, after) -> before : go (skipSequence $ BS.drop 1 after)
    skipSequence bytes = case BS.uncons bytes of
        Just (91, more) -> BS.drop 1 $ BS.dropWhile (not . final) more
        _ -> bytes
    final :: Word8 -> Bool
    final b = b >= 0x40 && b <= 0x7e


-- | A tracing time, @2026-12-10T07:06:08.540818Z@.
parseStamp :: ByteString -> Maybe UTCTime
parseStamp raw = do
    let t = decode raw
    (year, t1) <- num 4 t
    (month, t2) <- after '-' t1 >>= num 2
    (day, t3) <- after '-' t2 >>= num 2
    (hour, t4) <- after 'T' t3 >>= num 2
    (minute, t5) <- after ':' t4 >>= num 2
    (second, t6) <- after ':' t5 >>= num 2
    let (fraction, t7) = case T.uncons t6 of
            Just ('.', more) -> T.span isDigit more
            _ -> ("", t6)
    guard $ t7 == "Z" && T.length fraction <= 12 && hour < 24 && minute < 60 && second < 61
    date <- fromGregorianValid (fromIntegral year) month day
    let pico = read (T.unpack $ T.take 12 $ fraction <> T.replicate 12 "0") :: Integer
        seconds = fromIntegral (hour * 3600 + minute * 60 + second) * 1_000_000_000_000 + pico
    pure $ UTCTime date $ picosecondsToDiffTime seconds
  where
    num n t = do
        let (digits, more) = T.splitAt n t
        guard $ T.length digits == n && T.all isDigit digits
        pure (read (T.unpack digits) :: Int, more)
    after c t = T.uncons t >>= \(c', more) -> if c == c' then Just more else Nothing


decode :: ByteString -> Text
decode = TE.decodeUtf8Lenient


------------------------------------------------------------------------
-- Messages

-- | @37.8 fps, 26.5 ms/frame (...), 4977 draws/frame; ...; the card about
-- 99% busy@.
parseFrame :: Text -> Maybe FrameFigures
parseFrame = parseAll $ do
    fps <- decimal <* lit " fps, "
    msPerFrame <- decimal <* lit " ms/frame ("
    _ <- till "), "
    draws <- decimal <* lit " draws/frame; "
    tailText <- rest
    let busyPercent = parseAll (lit "the card about " *> decimal <* lit "% busy") $ last $ T.splitOn "; " tailText
    pure FrameFigures {fps, msPerFrame, draws, busyPercent}


-- | After @  card memory, the system's count: @.
parseCardMemory :: Text -> Maybe CardMemory
parseCardMemory = parseAll $ do
    ownInUse <- lit "the card's own in use " *> natural
    ownBudget <- lit " MB of a budget of " *> natural
    sharedInUse <- lit " MB, the PC's shared with the card in use " *> natural
    sharedTotal <- lit " MB of " *> natural <* lit " MB"
    pure CardMemory {ownInUse, ownBudget, sharedInUse, sharedTotal}


-- | After @the card's time by what ran (LARP_CARD_TIMES), per frame over @.
parseCardTimes :: Text -> Maybe CardTimes
parseCardTimes = parseAll $ do
    frames <- natural <* lit " frames: graphics queue "
    graphicsMs <- decimal <* lit " ms in " <* natural <* lit " kinds, compute queue "
    computeMs <- decimal <* lit " ms in " <* natural <* lit " kinds, "
    _ <- till "; the heaviest as ms a frame (stretches a frame, the longest stretch in ms): "
    heaviest <- till "; the draws of all pipelines by their last stage's program" <|> rest
    _ <- rest
    zones <- maybe (fail "zones") pure $ parseZones heaviest
    pure CardTimes {frames, graphicsMs, computeMs, zones}


-- | @NAME MS (STRETCHES, LONGEST); ...@. A part that does not read joins
-- the next (a name with @; @ in it).
parseZones :: Text -> Maybe [Zone]
parseZones text
    | T.null text = Just []
    | otherwise = go "" $ T.splitOn "; " text
  where
    go pending = \case
        [] -> if T.null pending then Just [] else Nothing
        part : more ->
            let whole = if T.null pending then part else pending <> "; " <> part
             in case zone whole of
                    Just z -> (z :) <$> go "" more
                    Nothing -> go whole more
    zone part = do
        (front, inner) <- breakLast " (" part
        (stretches, longestMs) <- parseAll ((,) <$> decimal <* lit ", " <*> decimal <* lit ")") inner
        (name, ms) <- breakLast " " front
        msPerFrame <- parseAll decimal ms
        guard $ not $ T.null name
        pure Zone {name, msPerFrame, stretches, longestMs}


-- | After @stall: @.
parseStall :: Text -> StallHead
parseStall text = case parts text of
    why : details -> StallHead {why, details}
    [] -> StallHead {why = text, details = []}


-- | After the flights' words: @: 10 flights, oldest first (the order they
-- land in): submissions [1534979, 1534980]@.
parseFlights :: Text -> Maybe [SubmissionNo]
parseFlights = parseAll $ do
    n <- lit ": " *> natural <* lit " flights, oldest first (the order they land in): submissions ["
    numbers <- commaSeparated natural <* lit "]"
    if fromIntegral (length numbers) == n then pure (map SubmissionNo numbers) else fail "count"


-- | After the flights' words: @, submission 1534979 (graphics queue, fence
-- 1937457), list 7 (8 of 32 as they run): [N commands noted, ]pipelines
-- {...}@.
parseFlightList :: Text -> Maybe FlightList
parseFlightList = parseAll $ do
    submission <- SubmissionNo <$> (lit ", submission " *> natural)
    queue <- lit " (" *> till " queue, fence "
    fence <- natural <* lit "), list "
    index <- natural <* lit " ("
    position <- natural <* lit " of "
    count <- natural <* lit " as they run): "
    commandsNoted <- optionalP $ natural <* lit " commands noted, "
    pipelines <- lit "pipelines " *> pipelineSet
    pure FlightList {submission, queue, fence, index, position, count, commandsNoted, pipelines}


-- | After the flights' words: @, submission S, list N command: TEXT@.
parseFlightCommand :: Text -> Maybe (SubmissionNo, Natural, Text)
parseFlightCommand = parseAll $ do
    submission <- SubmissionNo <$> (lit ", submission " *> natural)
    index <- lit ", list " *> natural <* lit " command: "
    (submission,index,) <$> rest


-- | After @the submission at the removal, @: @list 3 of 12: pipelines
-- {...}@.
parseRemovalList :: Text -> Maybe RemovalList
parseRemovalList = parseAll $ do
    index <- lit "list " *> natural
    count <- lit " of " *> natural <* lit ": pipelines "
    pipelines <- pipelineSet
    pure RemovalList {index, count, pipelines}


-- | After @device removal: @: @the submitting thread was between
-- submissions (10 submissions started and not finished), of 0 lists, for
-- 16092.2 ms; ...; submissions started 1534988 finished 1534978; ...@.
parseContext :: Text -> Maybe Context
parseContext text = do
    (phaseText, more) <- runP (lit "the submitting thread was " *> till ", of ") text
    (phase, cardText) <- firstJust [(p,) <$> T.stripPrefix (phaseWords p) phaseText | p <- [minBound .. maxBound]]
    card <- case cardText of
        "" -> Just CardNotSaid
        " (nothing of ours was running on the card)" -> Just NothingRunning
        _ -> OpenSubmissions <$> parseAll (lit " (" *> natural <* lit " submissions started and not finished)") cardText
    ((lists, forMs), _) <- runP ((,) <$> natural <* lit " lists, for " <*> decimal <* lit " ms") more
    let counters = do
            (_, after) <- breakAfter "submissions started " more
            fst <$> runP ((,) <$> natural <* lit " finished " <*> natural) after
    pure Context {phase, card, lists, forMs, started = fst <$> counters, finished = snd <$> counters}
  where
    phaseWords = \case
        BetweenSubmissions -> "between submissions"
        PreparingSubmission -> "preparing a submission"
        WaitingForCard -> "waiting for the card to run a submission"
        CopyingBack -> "copying back what a submission wrote"
    firstJust = foldr (<|>) Nothing


-- | A failure's text (@what; ...; device removed: REASON; ...@), when it
-- names a removed device.
parseFailure :: Text -> Maybe Failure
parseFailure text = do
    (front, back) <- breakLastOn "; device removed: " text
    let (what, afterWhat) = T.breakOn "; " front
        (reason, afterReason) = T.breakOn "; " back
        (details, notes) = notesOf $ T.drop 2 afterWhat
        hresult = do
            (digits, _) <- runP (lit "0x" *> takeWhileP isHexDigit) reason
            guard $ T.length digits == 8
            pure $ "0x" <> digits
        cause =
            fromMaybe OtherCause $
                parseAll (AheadOf <$> (lit "host GPU device removed after " *> natural) <*> (lit " submissions sent ahead of " *> natural <* lit " lists")) what
                    <|> parseAll (AfterSubmission <$> (lit "host GPU device removed after a submission of " *> natural <* lit " lists")) what
    pure
        Failure
            { text
            , what
            , cause
            , reason
            , hresult
            , details = details <> parts (T.drop 2 afterReason)
            , notes
            }


-- | The parts after the failure's first: the details up to the first note
-- (@list I of N, of its K: COMMAND@), then the notes; a note runs to the
-- next one, whatever it holds.
notesOf :: Text -> ([Text], [Note])
notesOf text
    | T.null text = ([], [])
    | otherwise = go [] $ T.splitOn "; " text
  where
    go details = \case
        [] -> (parts $ T.intercalate "; " $ reverse details, [])
        part : more -> case noteStart part of
            Just _ -> (parts $ T.intercalate "; " $ reverse details, notes (part : more))
            Nothing -> go (part : details) more
    notes = \case
        [] -> []
        part : more ->
            let (own, others) = break (isJust . noteStart) more
                whole = T.intercalate "; " (part : own)
             in maybe id (:) (noteStart whole) (notes others)
    noteStart = parseAll $ do
        list <- lit "list " *> natural
        lists <- lit " of " *> natural
        noted <- lit ", of its " *> natural <* lit ": "
        Note list lists noted <$> rest


-- | Text split at each @; @ outside brackets (a part such as @no debug
-- layer messages (A; B)@ stays whole); empty parts dropped.
parts :: Text -> [Text]
parts text = filter (not . T.null) $ go (0 :: Int) "" (T.unpack text)
  where
    go _ acc [] = [T.pack $ reverse acc]
    go depth acc (';' : ' ' : more) | depth <= 0 = T.pack (reverse acc) : go depth "" more
    go depth acc (c : more)
        | c `elem` ("([{" :: String) = go (depth + 1) (c : acc) more
        | c `elem` (")]}" :: String) = go (depth - 1) (c : acc) more
        | otherwise = go depth (c : acc) more


-- | A Rust set of names, @{"a", "b"}@, as pipelines.
pipelineSet :: P [Pipeline]
pipelineSet = do
    lit "{"
    names <- commaSeparated quotedString <* lit "}"
    pure $ map parsePipeline names


-- | @{"[compute 3b47...]", "[mesh H, pixel H]"}@, as pipelines.
parsePipelines :: Text -> Maybe [Pipeline]
parsePipelines = parseAll pipelineSet


-- | One pipeline's name.
parsePipeline :: Text -> Pipeline
parsePipeline name = case T.stripPrefix "[" name >>= T.stripSuffix "]" of
    Just inner
        | Just pass <- T.stripPrefix "layer: " inner -> LayerPass pass
        | Just programs <- traverse program (T.splitOn ", " inner) >>= NE.nonEmpty -> Programs programs
    _ -> OtherPipeline name
  where
    program part = case T.words part of
        [stage, hash] | T.all isLower stage, T.length hash == 16, T.all (\c -> isHexDigit c && c `notElem` ['A' .. 'F']) hash -> Just Program {stage, hash}
        _ -> Nothing


-- | Items separated by @, @; none is an empty list.
commaSeparated :: P a -> P [a]
commaSeparated item = do
    first' <- optionalP item
    case first' of
        Nothing -> pure []
        Just x -> (x :) <$> many (lit ", " *> item)


-- | Split at the last occurrence of the separator.
breakLast :: Text -> Text -> Maybe (Text, Text)
breakLast = breakLastOn


breakLastOn :: Text -> Text -> Maybe (Text, Text)
breakLastOn separator text = case T.breakOnEnd separator text of
    ("", _) -> Nothing
    (front, back) -> Just (T.dropEnd (T.length separator) front, back)


-- | The text before and after the first occurrence of the separator.
breakAfter :: Text -> Text -> Maybe (Text, Text)
breakAfter separator text = case T.breakOn separator text of
    (_, "") -> Nothing
    (front, back) -> Just (front, T.drop (T.length separator) back)


------------------------------------------------------------------------
-- JSON

instance ToJSON SubmissionNo where
    toJSON = toJSON . (.unSubmissionNo)


instance ToJSON Saying where
    toJSON =
        wordJson . \case
            Landing -> "landing"
            InTheLine -> "in-the-line"
            Unfinished -> "unfinished"


instance ToJSON Pipeline where
    toJSON = \case
        Programs programs -> object ["kind" .= ("programs" :: Text), "programs" .= programs]
        LayerPass pass -> object ["kind" .= ("layer" :: Text), "pass" .= pass]
        OtherPipeline name -> object ["kind" .= ("other" :: Text), "name" .= name]


instance ToJSON Program where
    toJSON = recordJson


instance ToJSON FrameFigures where
    toJSON = recordJson


instance ToJSON CardMemory where
    toJSON = recordJson


instance ToJSON StallHead where
    toJSON = recordJson


instance ToJSON Phase where
    toJSON =
        wordJson . \case
            BetweenSubmissions -> "between-submissions"
            PreparingSubmission -> "preparing"
            WaitingForCard -> "waiting-for-the-card"
            CopyingBack -> "copying-back"


instance ToJSON CardState where
    toJSON = \case
        CardNotSaid -> object ["kind" .= ("not-said" :: Text)]
        NothingRunning -> object ["kind" .= ("nothing-running" :: Text)]
        OpenSubmissions n -> object ["kind" .= ("open" :: Text), "submissions" .= n]


------------------------------------------------------------------------
-- Forcing: the pass keeps events, so they are taken in fully evaluated
-- (a value parsed lazily would keep its whole line).

instance NFData Event
instance NFData Saying
instance NFData SubmissionNo
instance NFData FlightList
instance NFData RemovalList
instance NFData Pipeline
instance NFData Program
instance NFData FrameFigures
instance NFData CardMemory
instance NFData CardTimes
instance NFData Zone
instance NFData StallHead
instance NFData Context
instance NFData Phase
instance NFData CardState
instance NFData Failure
instance NFData Cause
instance NFData Note
