{- | The removal report as text for a person at an 80-column terminal:
ASCII only (the owner's terminal font has little else), every line at
most 80 characters, long values wrapped or cut with @...@. The JSON
('Data.Aeson.toJSON' of 'Removal') has everything; the text picks:

- per stuck list, its counts and passes and its noted commands, and
  the programs once each, grouped by the lists that bind them (so the
  programs several lists share come first);
- of the card times, the queues' totals, the twelve heaviest zones at
  the last line and the four that grew most, in the last seven lines.
-}
module LarpTools.PlayLog.Render
    ( renderRemovals
    , width
    ) where

import Control.Applicative ((<|>))
import Data.Char (isAscii, isPrint)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Scientific (FPFormat (..), Scientific, formatScientific)
import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime (..), defaultTimeLocale, diffUTCTime, formatTime)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.PlayLog.Line
    ( CardMemory (..)
    , CardState (..)
    , FrameFigures (..)
    , Phase (..)
    , Pipeline (..)
    , Program (..)
    , StallHead (..)
    , SubmissionNo (..)
    )
import LarpTools.PlayLog.Removal
    ( CardTimesWindow (..)
    , ChosenBy (..)
    , Column (..)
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
    )
import LarpTools.PlayLog.Scan (LastFrame (..), StallReport (..))
import LarpTools.Styled (Emphasis (..), Styled, emphasise, mapStyled, plain, stripEndStyled, styledLines)


-- | The widest line.
width :: Int
width = 80


-- | Every removal found in the log, one after another; the stuck
-- submission is marked as what to look at.
renderRemovals :: [Removal] -> Styled
renderRemovals removals =
    styledLines $ map (mapStyled ascii) $ concat $ zipWith (removalLines $ length removals) [1 ..] removals


-- | One removal's lines.
removalLines :: Int -> Int -> Removal -> [Styled]
removalLines total n r =
    plain header
        : map plain (failureLines r <> submittingLines r)
            <> blankThen (flightLines r)
            <> blankThen (maybe [] stuckLines r.stuck)
            <> blankThen (map plain $ frameLines r)
            <> blankThen (map plain $ stallLines r)
            <> blankThen (map plain $ maybe [] cardTimesLines r.cardTimes)
            <> blankThen (map plain $ noteLines "remark" r.remarks)
            <> blankThen (map plain $ noteLines "warning" r.warnings)
            <> [""]
  where
    header =
        "== device removal "
            <> (if total > 1 then tshow n <> " of " <> tshow total <> " " else "")
            <> "at line "
            <> tshow r.line
            <> maybe "" ((", " <>) . fullTime) r.at


failureLines :: Removal -> [Text]
failureLines r = case r.failure of
    Nothing -> ["error:    (no failure line; the log may end early)"]
    Just f ->
        wrapLabel "error:    " f.what
            <> wrapLabel "reason:   " f.reason
            <> concatMap (wrapLabel "detail:   ") f.details
            <> [ "said:     "
                    <> tshow f.copies
                    <> (if f.copies == 1 then " time" else " times (the error line and the loader's echo), counted once")
               | f.copies /= 0
               ]
            <> [ "notes:    "
                    <> tshow f.notes
                    <> " last noted commands, for the lists of every flight; the stuck"
               | f.notes > 0
               ]
            <> ["          submission's are shown with its lists" | f.notes > 0]


submittingLines :: Removal -> [Text]
submittingLines r = case r.submitting of
    Nothing -> ["thread:   (no context line)"]
    Just s ->
        wrapLabel
            "thread:   "
            ( "the submitting thread was "
                <> phaseWords s.phase
                <> " for "
                <> fixed 1 s.forMs
                <> " ms, since about "
                <> clock s.since
                <> case s.card of
                    CardNotSaid -> ""
                    NothingRunning -> "; nothing of ours was running on the card"
                    OpenSubmissions k -> "; " <> tshow k <> " submissions started and not finished"
                <> maybe "" (\v -> "; started " <> tshow v) s.started
                <> maybe "" (\v -> ", finished " <> tshow v) s.finished
            )
  where
    phaseWords = \case
        BetweenSubmissions -> "between submissions"
        PreparingSubmission -> "preparing a submission"
        WaitingForCard -> "waiting for the card to run a submission"
        CopyingBack -> "copying back what a submission wrote"


flightLines :: Removal -> [Styled]
flightLines r
    | null r.flights = ["in flight: none said"]
    | otherwise =
        plain ("in flight, oldest first: " <> tshow (length r.flights) <> " submissions")
            : "  submission  queue       fence      lists  programs"
            : map row r.flights
                <> ["  (-: no line said its lists)" | any (null . (.lists)) r.flights]
  where
    row f =
        stripEndStyled $
            plain
                ( "  "
                    <> padR 12 (tshow f.number.unSubmissionNo)
                    <> padR 12 (fromMaybe "-" f.queue)
                    <> padL 9 (maybe "-" tshow f.fence)
                    <> padL 7 (maybe "-" tshow f.lists)
                    <> padL 10 (tshow f.programs)
                )
                <> case f.standing of
                    StuckHere -> "  " <> emphasise Focus "<- stuck"
                    Finished -> "  finished"
                    Later -> ""


stuckLines :: Stuck -> [Styled]
stuckLines s =
    markLabel
        "stuck:"
        $ wrapLabel
            "stuck:    "
            ( maybe "the submitting thread's own submission" (("submission " <>) . tshow . (.unSubmissionNo)) s.number
                <> maybe "" (\q -> " (" <> q <> " queue" <> maybe "" ((", fence " <>) . tshow) s.fence <> ")") s.queue
                <> ", "
                <> tshow (length s.lists)
                <> " lists; "
                <> case s.chosenBy of
                    ByCounters -> "the oldest unfinished, by the counters"
                    OldestFlight -> "the oldest flight said (no counters name one)"
                    SubmittingThread -> "no flights were sent ahead"
            )
            <> concatMap listLines busy
            <> [ T.stripEnd line'
               | not (null idle)
               , line' <- wrapWords "  lists binding nothing, noting nothing: " "    " $ T.unwords $ map (tshow . (.index)) idle
               ]
            <> [""]
            <> programLines s
  where
    (busy, idle) = foldr (\l (b, i) -> if quiet l then (b, l : i) else (l : b, i)) ([], []) s.lists
    quiet l = null l.pipelines && null l.commands && maybe True (null . (.last)) l.lastNoted
    listLines l =
        wrapLabel
            "  "
            ( "list "
                <> tshow l.index
                <> maybe "" (\p -> " (" <> tshow p <> " of " <> tshow l.count <> ")") l.position
                <> ": "
                <> pipelineCounts l.pipelines
                <> maybe "" (\c -> ", " <> tshow c <> " commands noted") l.commandsNoted
            )
            <> concat
                [ ("    last noted, " <> tshow (length n.last) <> " of its " <> tshow n.noted <> ":") : map (("      " <>) . cut (width - 6)) n.last
                | Just n <- [l.lastNoted]
                , not (null n.last)
                ]
            <> [ "    noted, as said: " <> tshow (length l.commands) <> " commands; the last: " <> cut (width - 39) c
               | Just c <- [lastOf l.commands]
               ]
    lastOf = foldl (\_ x -> Just x) Nothing


-- | @15 pipelines (3 compute, 12 draws), passes: position copies@.
pipelineCounts :: [Pipeline] -> Text
pipelineCounts ps =
    tshow (length ps)
        <> " pipelines"
        <> (if null kinds then "" else " (" <> T.intercalate ", " kinds <> ")")
        <> (if null passes then "" else ", passes: " <> T.intercalate ", " passes)
  where
    compute = length [() | Programs (p :| _) <- ps, p.stage == "compute"]
    draws = length [() | Programs (p :| _) <- ps, p.stage /= "compute"]
    other = length [() | OtherPipeline _ <- ps]
    passes = [p | LayerPass p <- ps]
    kinds = [tshow k <> " " <> w | (k, w) <- [(compute, "compute"), (draws, "draw"), (other, "other")], k > 0]


-- | The programs once each, grouped by the lists that bind them.
programLines :: Stuck -> [Text]
programLines s =
    wrapLabel
        "programs: "
        ( tshow (length s.programs)
            <> " different, each counted once"
            <> (if null byStage then "" else " (" <> T.intercalate ", " [tshow k <> " " <> st | (st, k) <- byStage] <> ")")
        )
        <> concat
            [ ("  in " <> listsWords ls <> ":") : wrapItems "    " (map programText us)
            | (ls, us) <- groups
            ]
        <> [ T.stripEnd l
           | not (null s.passes)
           , l <- wrapWords "passes:   " "          " $ T.intercalate ", " [p.pass <> " (" <> listsWords p.lists <> ")" | p <- s.passes]
           ]
  where
    byStage = Map.toList $ Map.fromListWith (+) [(u.program.stage, 1 :: Int) | u <- s.programs]
    groups =
        sortOn (\(ls, _) -> (Down $ length ls, ls)) $
            Map.toList $
                Map.fromListWith (flip (<>)) [(u.lists, [u]) | u <- s.programs]
    programText u = u.program.stage <> " " <> u.program.hash
    listsWords = \case
        [i] -> "list " <> tshow i
        ls -> "lists " <> T.unwords (map tshow ls)


frameLines :: Removal -> [Text]
frameLines r = case r.frame of
    Nothing -> ["last frame line: none before the removal"]
    Just f ->
        ( "last frame line: "
            <> clock f.at
            <> " (line "
            <> tshow f.line
            <> ")"
            <> maybe "" (\t -> ", " <> seconds (diffUTCTime t f.at) <> " s before the removal") r.at
        )
            : ( "  "
                    <> fixed 1 f.figures.fps
                    <> " fps, "
                    <> fixed 1 f.figures.msPerFrame
                    <> " ms/frame, "
                    <> fixed 0 f.figures.draws
                    <> " draws/frame, "
                    <> maybe "the card's busy share unknown" (\b -> "the card about " <> fixed 0 b <> "% busy") f.figures.busyPercent
              )
            : [ "  card memory: own "
                    <> tshow m.ownInUse
                    <> " MB in use of a "
                    <> tshow m.ownBudget
                    <> " MB budget; shared "
                    <> tshow m.sharedInUse
                    <> " of "
                    <> tshow m.sharedTotal
                    <> " MB"
              | Just m <- [f.memory]
              ]


stallLines :: Removal -> [Text]
stallLines r
    | null r.stalls = ["stall reports since the last frame line: none"]
    | otherwise =
        ("stall reports since the last frame line: " <> tshow (length r.stalls))
            : concatMap report r.stalls
  where
    report s =
        wrapLabel ("  " <> clock s.at <> " ") s.stall.why
            <> concatMap (wrapLabel "    ") (take 1 s.stall.details)
            <> concatMap (wrapLabel "    ") s.threads


cardTimesLines :: CardTimesWindow -> [Text]
cardTimesLines w =
    wrapLabel
        "card times (ms a frame): "
        ( tshow (length w.columns)
            <> " lines"
            <> (if dropped > 0 then " (the last " <> tshow shownCount <> " shown)" else "")
            <> ", "
            <> clock w.from
            <> " to the stop at "
            <> clock w.to
        )
        <> [T.stripEnd $ "    " <> T.concat [padL 9 (hms c.at) | c <- shown] <> padL 9 "change"]
        <> total "graphics queue (all)" (.graphicsMs)
        <> (if any ((/= 0) . (.computeMs)) w.columns then total "compute queue (all)" (.computeMs) else [])
        <> concatMap row picked
        <> ["  (" <> tshow (length w.zones - length picked) <> " more zones in --json)" | length w.zones > length picked]
  where
    shownCount = min 7 $ length w.columns
    dropped = length w.columns - shownCount
    shown = drop dropped w.columns
    values vs = T.concat [padL 9 $ maybe "-" (fixed 3) v | v <- drop dropped vs]
    total name get =
        let vs = map (Just . get) w.columns
         in ["  " <> name, T.stripEnd $ "    " <> values vs <> padL 9 (signed $ change vs)]
    change vs = fromMaybe 0 (lastJust vs) - fromMaybe 0 (firstJust vs)
    firstJust = foldr (<|>) Nothing
    lastJust = firstJust . reverse
    heaviest = take 12 w.zones
    grown = take 4 $ filter (\z -> z.change > 0 && z.name `notElem` map (.name) heaviest) $ sortOn (Down . (.change)) w.zones
    picked = sortOn (\z -> Down $ lastJust z.values) (heaviest <> grown)
    row z = ["  " <> cut (width - 2) z.name, T.stripEnd $ "    " <> values z.values <> padL 9 (signed z.change)]


-- | A blank line, then the lines, when there are any.
blankThen :: [Styled] -> [Styled]
blankThen = \case
    [] -> []
    ls -> "" : ls


-- | The lines, the first one's label marked as what to look at.
markLabel :: Text -> [Text] -> [Styled]
markLabel label = \case
    first : rest
        | Just after <- T.stripPrefix label first -> (emphasise Focus label <> plain after) : map plain rest
    ls -> map plain ls


noteLines :: Text -> [Text] -> [Text]
noteLines what = concatMap (wrapLabel (what <> ": "))


------------------------------------------------------------------------
-- Text helpers

-- | The label, then the text wrapped under it.
wrapLabel :: Text -> Text -> [Text]
wrapLabel label = wrapWords label (T.replicate (T.length label) " ")


-- | Words filled into lines of at most 'width' columns: the first after
-- @first@, the rest after @next@. A word too long for a line is cut.
wrapWords :: Text -> Text -> Text -> [Text]
wrapWords first next text = go first (T.words text) []
  where
    go prefix [] acc = [prefix <> T.unwords (reverse acc) | not (null acc)] <> [T.stripEnd prefix | null acc && prefix == first]
    go prefix (w : ws) acc
        | null acc = go prefix ws [cut (width - T.length prefix) w]
        | T.length (prefix <> T.unwords (reverse (w : acc))) <= width = go prefix ws (w : acc)
        | otherwise = (prefix <> T.unwords (reverse acc)) : go next (w : ws) []


-- | Items filled into lines, two spaces apart.
wrapItems :: Text -> [Text] -> [Text]
wrapItems indent = go []
  where
    go acc [] = [indent <> T.intercalate "  " (reverse acc) | not (null acc)]
    go acc (i : is)
        | null acc = go [i] is
        | T.length (indent <> T.intercalate "  " (reverse (i : acc))) <= width = go (i : acc) is
        | otherwise = (indent <> T.intercalate "  " (reverse acc)) : go [] (i : is)


-- | At most @n@ characters, ending in @...@ when cut.
cut :: Int -> Text -> Text
cut n t
    | T.length t <= n = t
    | otherwise = T.take (max 0 (n - 3)) t <> "..."


padL, padR :: Int -> Text -> Text
padL n = T.justifyRight n ' '
padR n = T.justifyLeft n ' '


-- | Only printable ASCII: anything else (from the log) as @?@.
ascii :: Char -> Char
ascii c = if isAscii c && isPrint c then c else '?'


fixed :: Int -> Scientific -> Text
fixed n = T.pack . formatScientific Fixed (Just n)


signed :: Scientific -> Text
signed v = (if v > 0 then "+" else "") <> fixed 3 v


seconds :: NominalDiffTime -> Text
seconds = fixed 1 . realToFrac


-- | @2026-12-10 07:06:08.581251Z@.
fullTime :: UTCTime -> Text
fullTime t = T.pack (formatTime defaultTimeLocale "%Y-%m-%d " t) <> clockWith 6 t <> "Z"


-- | @07:06:08.581@.
clock :: UTCTime -> Text
clock = clockWith 3


-- | @07:06:08@.
hms :: UTCTime -> Text
hms = T.pack . formatTime defaultTimeLocale "%H:%M:%S"


clockWith :: Int -> UTCTime -> Text
clockWith digits t =
    hms t <> "." <> T.justifyRight digits '0' (tshow (picos `div` (10 ^ (12 - digits))))
  where
    picos = (truncate (realToFrac (utctDayTime t) * 1_000_000_000_000 :: Rational) :: Integer) `mod` 1_000_000_000_000


tshow :: (Show a) => a -> Text
tshow = T.pack . show
