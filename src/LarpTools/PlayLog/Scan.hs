{- | The pass over a play log, one line at a time, keeping only what a
removal report reads: the last frame line, the card-times lines of the
last stretch, the stall reports since the last frame line, and the lines
of each removal. Memory stays bounded however long the log is (a long
run writes over 100 MB).

A removal's lines (the flights, the context, the failure and its echo)
come as one burst: the first of them opens it, with what was kept before
it, and the next frame line or the log's end closes it. A burst whose
lines name no removal (a diagnostics build's @unfinished@ flights after a
long wait that then ended) is dropped by the analysis, not here.
-}
module LarpTools.PlayLog.Scan
    ( -- * The pass
      Scan
    , startScan
    , scanLine
    , scanEvent
    , finishScan

      -- * What it keeps
    , Burst (..)
    , Before (..)
    , Said (..)
    , LastFrame (..)
    , Stamped (..)
    , StallReport (..)
    ) where

import Control.DeepSeq (NFData, deepseq, force)
import Data.Aeson (ToJSON (..))
import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)

import LarpTools.PlayLog.Json (recordJson)
import LarpTools.PlayLog.Line
    ( CardMemory
    , CardTimes
    , Event (..)
    , FrameFigures
    , StallHead
    , parseLine
    )


-- | A value said at a time.
data Stamped a = Stamped
    { at :: UTCTime
    , value :: a
    }
    deriving stock (Generic, Eq, Show)


-- | The last frame line before a removal, with the card memory line said
-- after it.
data LastFrame = LastFrame
    { at :: UTCTime
    , line :: Natural
    , figures :: FrameFigures
    , memory :: Maybe CardMemory
    }
    deriving stock (Generic, Eq, Show)


-- | A stall report: its first line and its lines about threads.
data StallReport = StallReport
    { at :: UTCTime
    , line :: Natural
    , stall :: StallHead
    , threads :: [Text]
    }
    deriving stock (Generic, Eq, Show)


-- | What was kept when a removal's first line came.
data Before = Before
    { frame :: Maybe LastFrame
    , cardTimes :: [Stamped CardTimes]
    -- ^ Oldest first; those within the kept stretch of the newest.
    , stalls :: [StallReport]
    -- ^ Oldest first; since the last frame line.
    }
    deriving stock (Generic, Eq, Show)


-- | A line of a removal, with its number in the log (from 1).
data Said = Said
    { line :: Natural
    , event :: Event
    }
    deriving stock (Generic, Eq, Show)


-- | One removal's lines, in the log's order, and what came before them.
data Burst = Burst
    { before :: Before
    , said :: [Said]
    }
    deriving stock (Generic, Eq, Show)


-- | The pass so far.
data Scan = Scan
    { keep :: !NominalDiffTime
    , lineNo :: !Natural
    , lastFrame :: !(Maybe LastFrame)
    , recentTimes :: ![Stamped CardTimes]
    -- ^ Newest first.
    , recentStalls :: ![StallReport]
    -- ^ Newest first.
    , open :: !(Maybe OpenBurst)
    , bursts :: ![Burst]
    -- ^ Newest first.
    }


-- | A burst being read: its lines newest first.
data OpenBurst = OpenBurst
    { openBefore :: !Before
    , openSaid :: ![Said]
    }


-- | Before the first line; card-times lines are kept for this long
-- before the newest one.
startScan :: NominalDiffTime -> Scan
startScan keep =
    Scan {keep, lineNo = 0, lastFrame = Nothing, recentTimes = [], recentStalls = [], open = Nothing, bursts = []}


-- | Take in the next raw line (bytes, without its newline).
scanLine :: Scan -> ByteString -> Scan
scanLine scan raw =
    let numbered = scan {lineNo = scan.lineNo + 1}
     in maybe numbered (\event -> event `deepseq` scanEvent numbered event) $ parseLine raw


-- | Take in the event the current line says.
scanEvent :: Scan -> Event -> Scan
scanEvent scan event = case event of
    FrameSaid at figures ->
        (closeBurst scan) {lastFrame = Just LastFrame {at, line = scan.lineNo, figures, memory = Nothing}, recentStalls = []}
    CardMemorySaid memory -> scan {lastFrame = force $ (\f -> f {memory = Just memory}) <$> scan.lastFrame}
    CardTimesSaid at times ->
        let kept = force $ Stamped at times : takeWhile (\s -> diffUTCTime at s.at <= scan.keep) scan.recentTimes
         in scan {recentTimes = kept}
    StallSaid at stall -> onStalls (StallReport {at, line = scan.lineNo, stall, threads = []} :) scan
    StallThreadSaid text -> onStalls (\case newest : older -> newest {threads = newest.threads <> [text]} : older; [] -> []) scan
    FlightsSaid {} -> burst
    FlightListSaid {} -> burst
    FlightCommandSaid {} -> burst
    RemovalListSaid {} -> burst
    ContextSaid {} -> burst
    RemarkSaid {} -> burst
    FailureSaid {} -> burst
    FailureEchoed {} -> burst
  where
    burst =
        let opened = fromMaybe OpenBurst {openBefore = beforeNow scan, openSaid = []} scan.open
            !now = opened {openSaid = Said scan.lineNo event : opened.openSaid}
         in scan {open = Just now}


-- | Change the stall reports since the last frame line (newest first),
-- and an open burst's copy of them.
onStalls :: ([StallReport] -> [StallReport]) -> Scan -> Scan
onStalls change scan =
    scan
        { recentStalls = force $ change scan.recentStalls
        , open = (\o -> let !b = force $ withStalls o.openBefore in o {openBefore = b}) <$> scan.open
        }
  where
    withStalls Before {frame, cardTimes, stalls} = Before {frame, cardTimes, stalls = reverse $ change $ reverse stalls}


-- | What is kept now, for a burst that opens.
beforeNow :: Scan -> Before
beforeNow scan = force Before {frame = scan.lastFrame, cardTimes = reverse scan.recentTimes, stalls = reverse scan.recentStalls}


-- | End the open burst, if any.
closeBurst :: Scan -> Scan
closeBurst scan = case scan.open of
    Nothing -> scan
    Just o -> scan {open = Nothing, bursts = Burst {before = o.openBefore, said = reverse o.openSaid} : scan.bursts}


-- | The bursts, in the log's order, after the last line.
finishScan :: Scan -> [Burst]
finishScan = reverse . (.bursts) . closeBurst


instance ToJSON LastFrame where
    toJSON = recordJson


instance ToJSON StallReport where
    toJSON = recordJson


instance (NFData a) => NFData (Stamped a)
instance NFData LastFrame
instance NFData StallReport
instance NFData Before
instance NFData Said
instance NFData Burst
