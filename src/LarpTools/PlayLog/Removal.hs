{- | A device removal, read from its burst of lines: what failed, what the
submitting thread was doing, the submissions in flight, the one the card
stood in, what it binds and noted, and the figures from before the stop.
Every decision here is pure.

What the lines mean (larp's @host.rs@):

- The flights are submissions sent ahead and not yet landed, oldest
  first. With the device removed every fence reads as reached, so the
  flights the card finished and the one it stood in look alike; the
  removal's context says @submissions started S finished F@, so the one
  it stood in is the oldest unfinished, @F + 1@ ('chooseStuck').
- The last noted commands (@LARP_D3D12_DRED@) are said for every list of
  every flight, numbered over all of them in run order, and the failure
  is said twice (the error line and the loader's echo): raw counts
  double. 'dedupe' keeps one of each line; only the stuck submission's
  notes are placed on its lists.
-}
module LarpTools.PlayLog.Removal
    ( -- * The report
      Removal (..)
    , FailureFacts (..)
    , Submitting (..)
    , Flight (..)
    , Standing (..)
    , Stuck (..)
    , ChosenBy (..)
    , StuckList (..)
    , LastNoted (..)
    , ProgramUse (..)
    , PassUse (..)
    , CardTimesWindow (..)
    , Column (..)
    , ZoneRow (..)

      -- * Deciding
    , analyse
    , dedupe
    , chooseStuck
    , programUses
    , cardTimesWindow
    ) where

import Control.Applicative ((<|>))
import Data.Aeson (ToJSON (..))
import Data.Foldable (toList)
import Data.List (find, nub, nubBy, sortOn)
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Ord (Down (..))
import Data.Scientific (Scientific)
import Data.Set (Set)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, addUTCTime)
import GHC.Generics (Generic)
import Numeric.Natural (Natural)

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import LarpTools.PlayLog.Json (recordJson, wordJson)
import LarpTools.PlayLog.Line
    ( CardState (..)
    , CardTimes (..)
    , Cause (..)
    , Context (..)
    , Event (..)
    , Failure (..)
    , FlightList (..)
    , Note (..)
    , Phase (..)
    , Pipeline (..)
    , Program (..)
    , RemovalList (..)
    , Saying (..)
    , SubmissionNo (..)
    , Zone (..)
    )
import LarpTools.PlayLog.Scan (Before (..), Burst (..), LastFrame (..), Said (..), StallReport (..), Stamped (..))


-- | One device removal.
data Removal = Removal
    { line :: Natural
    -- ^ The failure's line in the log (else the burst's first).
    , at :: Maybe UTCTime
    -- ^ The failure's time (else the first time the burst says).
    , failure :: Maybe FailureFacts
    , submitting :: Maybe Submitting
    , flights :: [Flight]
    -- ^ Oldest first.
    , stuck :: Maybe Stuck
    , frame :: Maybe LastFrame
    -- ^ The last frame line before the removal.
    , stalls :: [StallReport]
    -- ^ Since that frame line.
    , cardTimes :: Maybe CardTimesWindow
    , remarks :: [Text]
    -- ^ The other @device removal:@ lines.
    , warnings :: [Text]
    -- ^ What did not add up (counters against the flights said, notes
    -- that could not be placed).
    }
    deriving stock (Generic, Eq, Show)


-- | The failure, counted once.
data FailureFacts = FailureFacts
    { what :: Text
    , reason :: Text
    , hresult :: Maybe Text
    , details :: [Text]
    , copies :: Natural
    -- ^ How many times the log says it (2: the error line and the echo).
    , notes :: Natural
    -- ^ Last noted commands it carries, over every list it names.
    }
    deriving stock (Generic, Eq, Show)


-- | What the submitting thread was doing, from the removal's context.
data Submitting = Submitting
    { phase :: Phase
    , card :: CardState
    , lists :: Natural
    , forMs :: Scientific
    , since :: UTCTime
    -- ^ The context's time less 'forMs': when the phase began (between
    -- submissions: when the last submission was sent).
    , started :: Maybe Natural
    , finished :: Maybe Natural
    }
    deriving stock (Generic, Eq, Show)


-- | A submission in flight.
data Flight = Flight
    { number :: SubmissionNo
    , queue :: Maybe Text
    , fence :: Maybe Natural
    , lists :: Maybe Natural
    -- ^ How many lists it runs, as said.
    , listsSaid :: Natural
    , programs :: Natural
    -- ^ Different programs its lists bind.
    , standing :: Standing
    , saidBy :: [Saying]
    }
    deriving stock (Generic, Eq, Show)


-- | A flight against the stuck one.
data Standing
    = -- | The counters say it finished.
      Finished
    | -- | The one the card stood in.
      StuckHere
    | -- | Sent after it.
      Later
    deriving stock (Eq, Show)


-- | The submission the card stood in, with its lists.
data Stuck = Stuck
    { number :: Maybe SubmissionNo
    -- ^ Unknown for the submitting thread's own submission.
    , chosenBy :: ChosenBy
    , queue :: Maybe Text
    , fence :: Maybe Natural
    , lists :: [StuckList]
    -- ^ In run order.
    , programs :: [ProgramUse]
    -- ^ Each program once.
    , passes :: [PassUse]
    }
    deriving stock (Generic, Eq, Show)


-- | How the stuck submission was picked.
data ChosenBy
    = -- | The oldest unfinished by the counters (finished + 1).
      ByCounters
    | -- | The oldest flight said (no counters, or they name no flight said).
      OldestFlight
    | -- | The submitting thread's own submission (no flights).
      SubmittingThread
    deriving stock (Eq, Show)


-- | One list of the stuck submission.
data StuckList = StuckList
    { index :: Natural
    , position :: Maybe Natural
    , count :: Natural
    , pipelines :: [Pipeline]
    , commandsNoted :: Maybe Natural
    , lastNoted :: Maybe LastNoted
    , commands :: [Text]
    -- ^ Its noted commands as said one per line (diagnostics builds;
    -- the first 400).
    }
    deriving stock (Generic, Eq, Show)


-- | A list's last noted commands, from the failure.
data LastNoted = LastNoted
    { noted :: Natural
    -- ^ All it noted.
    , last :: [Text]
    -- ^ The last few (larp says six), oldest first.
    }
    deriving stock (Generic, Eq, Show)


-- | A program, and the lists (by index) that bind it.
data ProgramUse = ProgramUse
    { program :: Program
    , lists :: [Natural]
    }
    deriving stock (Generic, Eq, Show)


-- | A pass of the layer's own, and the lists that run it.
data PassUse = PassUse
    { pass :: Text
    , lists :: [Natural]
    }
    deriving stock (Generic, Eq, Show)


-- | The card-times lines from before the stop.
data CardTimesWindow = CardTimesWindow
    { from :: UTCTime
    , to :: UTCTime
    -- ^ The stop.
    , columns :: [Column]
    , zones :: [ZoneRow]
    -- ^ Every zone a line names, heaviest last first.
    }
    deriving stock (Generic, Eq, Show)


-- | One card-times line.
data Column = Column
    { at :: UTCTime
    , frames :: Natural
    , graphicsMs :: Scientific
    , computeMs :: Scientific
    }
    deriving stock (Generic, Eq, Show)


-- | A zone's ms a frame per column ('Nothing': not among that line's
-- heaviest), and the change from the first column to the last (a zone
-- not among a line's heaviest counts as 0 there).
data ZoneRow = ZoneRow
    { name :: Text
    , values :: [Maybe Scientific]
    , change :: Scientific
    }
    deriving stock (Generic, Eq, Show)


------------------------------------------------------------------------
-- Deciding

-- | The removal a burst says, if it says one (a failure naming a removed
-- device, or the removal's context); card times over @window@ before the
-- stop.
analyse :: NominalDiffTime -> Burst -> Maybe Removal
analyse window burst
    | not $ any (removalLine . (.event)) said = Nothing
    | otherwise =
        Just
            Removal
                { line = maybe firstLine fst failureAt
                , at
                , failure = failureFacts
                , submitting
                , flights
                , stuck
                , frame = burst.before.frame
                , stalls = burst.before.stalls
                , cardTimes = stop >>= \t -> cardTimesWindow window t burst.before.cardTimes
                , remarks = [t | Said _ (RemarkSaid _ t) <- said]
                , warnings = counterWarning <> noteWarning
                }
  where
    said = dedupe burst.said
    firstLine = maybe 0 (.line) $ listToMaybe said
    removalLine = \case
        FailureSaid {} -> True
        FailureEchoed {} -> True
        ContextSaid {} -> True
        _ -> False
    failures = [(n, t, f) | Said n (FailureSaid t f) <- said]
    echoes = [f | Said _ (FailureEchoed f) <- said]
    failureAt = listToMaybe [(n, t) | (n, t, _) <- failures]
    -- One failure: the error line's, else the echo's.
    theFailure = listToMaybe ([f | (_, _, f) <- failures] <> echoes)
    failureFacts =
        theFailure <&&> \f ->
            FailureFacts
                { what = f.what
                , reason = f.reason
                , hresult = f.hresult
                , details = f.details
                , copies = fromIntegral $ length [() | Said _ e <- burst.said, sameFailure f e]
                , notes = fromIntegral $ length f.notes
                }
    context = listToMaybe [(t, c) | Said _ (ContextSaid t c) <- said]
    submitting =
        context <&&> \(t, c) ->
            Submitting
                { phase = c.phase
                , card = c.card
                , lists = c.lists
                , forMs = c.forMs
                , since = addUTCTime (negate $ msToSeconds c.forMs) t
                , started = c.started
                , finished = c.finished
                }
    at = (snd <$> failureAt) <|> listToMaybe (mapMaybe (eventAt . (.event)) said)
    -- When the card stopped: when the submitting thread's phase began,
    -- else the last frame line, else the removal.
    stop = ((.since) <$> submitting) <|> ((.at) <$> burst.before.frame) <|> at

    -- The flights: every list said once, grouped by submission.
    flightLists = [(s, l) | Said _ (FlightListSaid _ s l) <- said]
    summaries = [(s, ns) | Said _ (FlightsSaid _ s ns) <- said]
    numbers = Set.toAscList $ Set.fromList $ concatMap snd summaries <> map ((.submission) . snd) flightLists
    listsOf n = sortOn (.position) [l | (_, l) <- flightLists, l.submission == n]
    sayingsOf n = nub $ [s | (s, ns) <- summaries, n `elem` ns] <> [s | (s, l) <- flightLists, l.submission == n]
    chosen = chooseStuck (snd <$> context) numbers
    flights =
        [ Flight
            { number = n
            , queue = (.queue) <$> listToMaybe ls
            , fence = (.fence) <$> listToMaybe ls
            , lists = (.count) <$> listToMaybe ls
            , listsSaid = fromIntegral $ length ls
            , programs = fromIntegral $ Set.size $ Set.fromList [p | l <- ls, Programs ps <- l.pipelines, p <- toList ps]
            , standing = standingOf n
            , saidBy = sayingsOf n
            }
        | n <- numbers
        , let ls = listsOf n
        ]
    standingOf n
        | Just (s, _) <- chosen, s == n = StuckHere
        | Just f <- context >>= (.finished) . snd, n.unSubmissionNo <= f = Finished
        | otherwise = Later
    counterWarning = case (chosen, context >>= (.finished) . snd, numbers) of
        (Just (_, OldestFlight), Just f, n : _) ->
            [ "the counters say finished "
                <> tshow f
                <> ", so the oldest unfinished is "
                <> tshow (f + 1)
                <> ", which no flight line names; the oldest flight said is "
                <> tshow n.unSubmissionNo
            ]
        _ -> []

    -- The notes: placed on the lists the failure names, in run order.
    (placed, noteWarning) = maybe (Map.empty, []) (placeNotes said) theFailure
    commandsOf n i = [c | Said _ (FlightCommandSaid _ s i' c) <- said, s == n, i' == i]
    removalLists = nubBy (\a b -> a.index == b.index) [l | Said _ (RemovalListSaid _ l) <- said]
    stuck = case chosen of
        Just (n, by) ->
            let ls = listsOf n
                stuckLists =
                    [ StuckList
                        { index = l.index
                        , position = Just l.position
                        , count = l.count
                        , pipelines = l.pipelines
                        , commandsNoted = l.commandsNoted
                        , lastNoted = Map.lookup (Just n, l.index) placed
                        , commands = commandsOf n l.index
                        }
                    | l <- ls
                    ]
             in Just $ stuckOf (Just n) by ((.queue) <$> listToMaybe ls) ((.fence) <$> listToMaybe ls) stuckLists
        Nothing
            | not (null removalLists) ->
                Just $
                    stuckOf Nothing SubmittingThread Nothing Nothing $
                        [ StuckList
                            { index = l.index
                            , position = Nothing
                            , count = l.count
                            , pipelines = l.pipelines
                            , commandsNoted = Nothing
                            , lastNoted = Map.lookup (Nothing, l.index) placed
                            , commands = []
                            }
                        | l <- sortOn (.index) removalLists
                        ]
            | otherwise -> Nothing
    stuckOf number chosenBy queue fence ls =
        Stuck
            { number
            , chosenBy
            , queue
            , fence
            , lists = ls
            , programs = programUses [(l.index, l.pipelines) | l <- ls]
            , passes = passUses [(l.index, l.pipelines) | l <- ls]
            }


-- | One of each line a removal's burst says twice: the failure and its
-- echo (the same text), a flights line said again, a list of a flight
-- said again (by submission and list, by any of the reports). Everything
-- else stays, in order: a list may note the same command twice.
dedupe :: [Said] -> [Said]
dedupe = go Set.empty
  where
    go _ [] = []
    go seen (s : more) = case key s.event of
        Just k
            | Set.member k seen -> go seen more
            | otherwise -> s : go (Set.insert k seen) more
        Nothing -> s : go seen more
    key = \case
        FailureSaid _ f -> Just $ FailureKey f.text
        FailureEchoed f -> Just $ FailureKey f.text
        FlightsSaid _ s ns -> Just $ FlightsKey s ns
        FlightListSaid _ _ l -> Just $ ListKey l.submission l.index
        RemovalListSaid _ l -> Just $ RemovalListKey l.index
        ContextSaid _ c -> Just $ ContextKey $ T.pack $ show c
        _ -> Nothing


-- | What makes two lines the same line said again.
data Key
    = FailureKey Text
    | FlightsKey Saying [SubmissionNo]
    | ListKey SubmissionNo Natural
    | RemovalListKey Natural
    | ContextKey Text
    deriving stock (Eq, Ord)


-- | The submission the card stood in: the oldest unfinished by the
-- counters when a flight has that number, else the oldest flight said;
-- with no flight said, the counters' alone. It depends on the numbers
-- only, never on the order the lines came in.
chooseStuck :: Maybe Context -> [SubmissionNo] -> Maybe (SubmissionNo, ChosenBy)
chooseStuck context flights =
    byCounters (`elem` flights) <|> oldest <|> byCounters (const True)
  where
    counted = (\f -> SubmissionNo (f + 1)) <$> (context >>= (.finished))
    byCounters ok = counted >>= \n -> if ok n then Just (n, ByCounters) else Nothing
    oldest = (,OldestFlight) <$> safeMinimum flights
    safeMinimum xs = if null xs then Nothing else Just (minimum xs)


-- | The notes of the failure, by the list they belong to (submission and
-- list index; no submission for the submitting thread's own lists), and
-- a warning when they cannot be placed.
placeNotes :: [Said] -> Failure -> (Map (Maybe SubmissionNo, Natural) LastNoted, [Text])
placeNotes said failure
    | null failure.notes = (Map.empty, [])
    | otherwise = case failure.cause of
        AheadOf _ total
            | fromIntegral (length runs) == total && all ((== total) . (.lists)) failure.notes ->
                (byList [(fst <$> runAt n, snd <$> runAt n) | n <- failure.notes], [])
            | otherwise -> (Map.empty, [unplaced $ "the failure names " <> tshow total <> " lists, the flight lines " <> tshow (length runs)])
        AfterSubmission total
            | all ((== total) . (.lists)) failure.notes -> (byList [(Just Nothing, Just n.list) | n <- failure.notes], [])
            | otherwise -> (Map.empty, [unplaced "their list counts differ from the failure's"])
        OtherCause -> (Map.empty, [unplaced "the failure does not say which lists it names"])
  where
    -- The lists the failure names, in run order: the landing flights in
    -- the order said, each one's lists as they run.
    landing = case [ns | Said _ (FlightsSaid _ Landing ns) <- said] of
        ns : _ -> ns
        [] -> nub [l.submission | Said _ (FlightListSaid _ Landing l) <- said]
    runs =
        [ (Just s, l.index)
        | s <- landing
        , l <- sortOn (.position) [l | Said _ (FlightListSaid _ Landing l) <- said, l.submission == s]
        ]
    runAt n = listToMaybe $ drop (fromIntegral n.list) runs
    byList entries =
        Map.fromListWith
            (\new old -> old {last = old.last <> new.last})
            [ ((sub, i), LastNoted {noted = n.noted, last = [n.command]})
            | ((Just sub, Just i), n) <- zip entries failure.notes
            ]
    unplaced why = "the last noted commands (" <> tshow (length failure.notes) <> ") are not placed on lists: " <> why


-- | Each program once, with the lists that bind it, the most-bound first
-- (then by stage and hash).
programUses :: [(Natural, [Pipeline])] -> [ProgramUse]
programUses lists =
    sortOn (\u -> (Down $ length u.lists, u.program)) $
        [ProgramUse {program, lists = Set.toAscList ls} | (program, ls) <- Map.toList uses]
  where
    uses :: Map Program (Set Natural)
    uses = Map.fromListWith Set.union [(p, Set.singleton i) | (i, ps) <- lists, Programs programs <- ps, p <- toList programs]


-- | Each pass of the layer's own once, with the lists that run it.
passUses :: [(Natural, [Pipeline])] -> [PassUse]
passUses lists =
    [PassUse {pass, lists = Set.toAscList ls} | (pass, ls) <- Map.toList uses]
  where
    uses = Map.fromListWith Set.union [(p, Set.singleton i) | (i, ps) <- lists, LayerPass p <- ps]


-- | The card-times lines from @window@ before the stop up to it, as
-- columns, and every zone they name.
cardTimesWindow :: NominalDiffTime -> UTCTime -> [Stamped CardTimes] -> Maybe CardTimesWindow
cardTimesWindow window stop lines'
    | null inWindow = Nothing
    | otherwise =
        Just
            CardTimesWindow
                { from
                , to = stop
                , columns = [Column {at = s.at, frames = s.value.frames, graphicsMs = s.value.graphicsMs, computeMs = s.value.computeMs} | s <- inWindow]
                , zones = sortOn (\r -> (Down $ lastValue r, r.name)) rows
                }
  where
    from = addUTCTime (negate window) stop
    inWindow = [s | s <- lines', s.at >= from, s.at <= stop]
    names = nub [z.name | s <- inWindow, z <- s.value.zones]
    valueIn name s = (.msPerFrame) <$> find ((== name) . (.name)) s.value.zones
    rows =
        [ ZoneRow {name, values, change = fromMaybe 0 (lastOf values) - fromMaybe 0 (headOf values)}
        | name <- names
        , let values = map (valueIn name) inWindow
        ]
    lastValue r = lastOf r.values
    headOf = \case
        v : _ -> v
        [] -> Nothing
    lastOf = headOf . reverse


------------------------------------------------------------------------
-- JSON

instance ToJSON Removal where
    toJSON = recordJson


instance ToJSON FailureFacts where
    toJSON = recordJson


instance ToJSON Submitting where
    toJSON = recordJson


instance ToJSON Flight where
    toJSON = recordJson


instance ToJSON Standing where
    toJSON =
        wordJson . \case
            Finished -> "finished"
            StuckHere -> "stuck"
            Later -> "later"


instance ToJSON Stuck where
    toJSON = recordJson


instance ToJSON ChosenBy where
    toJSON =
        wordJson . \case
            ByCounters -> "counters"
            OldestFlight -> "oldest-flight"
            SubmittingThread -> "submitting-thread"


instance ToJSON StuckList where
    toJSON = recordJson


instance ToJSON LastNoted where
    toJSON = recordJson


instance ToJSON ProgramUse where
    toJSON = recordJson


instance ToJSON PassUse where
    toJSON = recordJson


instance ToJSON CardTimesWindow where
    toJSON = recordJson


instance ToJSON Column where
    toJSON = recordJson


instance ToJSON ZoneRow where
    toJSON = recordJson


------------------------------------------------------------------------
-- Helpers

-- | The time a line says, if it says one.
eventAt :: Event -> Maybe UTCTime
eventAt = \case
    FrameSaid t _ -> Just t
    CardTimesSaid t _ -> Just t
    StallSaid t _ -> Just t
    FlightsSaid t _ _ -> Just t
    FlightListSaid t _ _ -> Just t
    RemovalListSaid t _ -> Just t
    ContextSaid t _ -> Just t
    RemarkSaid t _ -> Just t
    FailureSaid t _ -> Just t
    CardMemorySaid _ -> Nothing
    StallThreadSaid _ -> Nothing
    FlightCommandSaid {} -> Nothing
    FailureEchoed _ -> Nothing


-- | The event says this failure (as the error line or the echo).
sameFailure :: Failure -> Event -> Bool
sameFailure f = \case
    FailureSaid _ g -> g.text == f.text
    FailureEchoed g -> g.text == f.text
    _ -> False


msToSeconds :: Scientific -> NominalDiffTime
msToSeconds ms = realToFrac ms / 1000


tshow :: (Show a) => a -> Text
tshow = T.pack . show


(<&&>) :: Maybe a -> (a -> b) -> Maybe b
(<&&>) = flip fmap
