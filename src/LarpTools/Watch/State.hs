{- | What @watch@ remembers between checks, in a JSON file under the XDG
state directory, one per host: when the last check started, which
entries it already reported (an entry can fall in two checks' windows),
the last head reported as moved per pull request, and each of our pull
requests' last mergeability read (a conflict is two false reads in a
row) and last 'Readiness' (a change ends a wait). A missing file is a
first run; a file that does not decode is an error, never silently
replaced. The file is version 2; a version 1 file, from before readiness
was kept, reads as one with none, and is written back as version 2, so an
older larp-tools stops at it rather than dropping the readiness.
-}
module LarpTools.Watch.State
    ( WatchState (..)
    , SeenKey (..)
    , emptyState
    , isSeen
    , markSeen
    , seenLimit
    , stateVersion
    , encodeState
    , decodeState
    , stateFilePath
    , loadState
    , saveState
    ) where

import Control.Exception (IOException, try)
import Data.Aeson (Value (..), object, withObject, (.:), (.=))
import Data.Aeson.Types (Parser, parseEither)
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import Data.Sequence (Seq)
import Data.Text (Text)
import Data.Time (UTCTime)
import System.Directory
    ( XdgDirectory (XdgState)
    , createDirectoryIfMissing
    , doesFileExist
    , getXdgDirectory
    , renameFile
    )
import System.FilePath (takeDirectory)
import Text.Read (readMaybe)

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as T

import LarpTools.Forge.Pull (Readiness (..), mergeStatusName, parseMergeStatus, parseReviewDecision, reviewDecisionName)
import LarpTools.Forge.Review (ReviewCommentId (..), ReviewId (..))
import LarpTools.Forge.Timeline (TimelineId (..))
import LarpTools.Forge.Types (ForgeNumber (..), HostId (..), Sha, mkSha, renderSha)
import LarpTools.IOProblem (describeIOProblem, ioProblem)


-- | The remembered state.
data WatchState = WatchState
    { since :: Maybe UTCTime
    -- ^ When the last successful check started; 'Nothing' before the
    -- first.
    , seen :: Seq SeenKey
    -- ^ Entries already reported, oldest first, at most 'seenLimit'.
    , reportedHeads :: Map ForgeNumber Sha
    -- ^ Per pull request, the last head reported as moved.
    , lastMergeable :: Map ForgeNumber Bool
    -- ^ Per open pull request of ours, the last @mergeable@ read.
    , lastReadiness :: Map ForgeNumber Readiness
    -- ^ Per open pull request of ours, the last readiness read; a status
    -- not worked out keeps the one before it.
    }
    deriving stock (Eq, Show)


-- | A reported entry, by the forge's id for it.
data SeenKey
    = SeenTimeline TimelineId
    | SeenReview ReviewId
    | SeenLine ReviewCommentId
    deriving stock (Eq, Ord, Show)


-- | Before any check.
emptyState :: WatchState
emptyState = WatchState Nothing Seq.empty Map.empty Map.empty Map.empty


-- | Whether the entry was reported before.
isSeen :: WatchState -> SeenKey -> Bool
isSeen state key = key `elem` state.seen


-- | Remember entries as reported, keeping the newest 'seenLimit'.
markSeen :: [SeenKey] -> WatchState -> WatchState
markSeen keys state =
    state {seen = trim $ state.seen <> Seq.fromList (newOnly Set.empty keys)}
  where
    trim s = Seq.drop (Seq.length s - seenLimit) s
    newOnly _ [] = []
    newOnly kept (k : ks)
        | isSeen state k || Set.member k kept = newOnly kept ks
        | otherwise = k : newOnly (Set.insert k kept) ks


-- | How many reported entries are remembered: far more than one check's
-- window holds.
seenLimit :: Int
seenLimit = 5000


-- | The version written: 2 since readiness is kept.
stateVersion :: Int
stateVersion = 2


-- | The file's JSON.
encodeState :: WatchState -> LBS.ByteString
encodeState state =
    Aeson.encode $
        object
            [ "version" .= stateVersion
            , "since" .= state.since
            , "seen" .= map renderKey (toList state.seen)
            , "reported-heads" .= byNumber renderSha state.reportedHeads
            , "mergeable" .= byNumber id state.lastMergeable
            , "readiness" .= byNumber readinessJson state.lastReadiness
            ]
  where
    readinessJson r =
        object ["decision" .= fmap reviewDecisionName r.decision, "status" .= fmap mergeStatusName r.status]
    byNumber :: (Aeson.ToJSON b) => (a -> b) -> Map ForgeNumber a -> Value
    byNumber f m =
        Object $
            KeyMap.fromList
                [(Key.fromString $ show n.unForgeNumber, Aeson.toJSON $ f v) | (n, v) <- Map.toList m]


-- | Read the file's JSON; the message names what is wrong.
decodeState :: LBS.ByteString -> Either Text WatchState
decodeState raw =
    either (Left . T.pack) Right $ Aeson.eitherDecode raw >>= parseEither stateParser


stateParser :: Value -> Parser WatchState
stateParser = withObject "watch state" $ \o -> do
    version <- o .: "version"
    if version `notElem` [1, stateVersion]
        then fail $ "version: unknown value " <> show version
        else do
            since <- o .: "since"
            seen <- o .: "seen" >>= traverse parseKey
            reportedHeads <- o .: "reported-heads" >>= byNumber (either (fail . T.unpack) pure . mkSha)
            lastMergeable <- o .: "mergeable" >>= byNumber pure
            lastReadiness <-
                if version == 1
                    then pure Map.empty
                    else o .: "readiness" >>= byNumber readinessParser
            pure WatchState {since, seen = Seq.fromList seen, reportedHeads, lastMergeable, lastReadiness}
  where
    readinessParser = withObject "readiness" $ \r -> do
        decision <- r .: "decision" >>= traverse (known "decision" parseReviewDecision)
        status <- r .: "status" >>= traverse (known "status" parseMergeStatus)
        pure Readiness {decision, status}
    known :: String -> (Text -> Maybe a) -> Text -> Parser a
    known field parse raw = maybe (fail $ field <> ": unknown value " <> show raw) pure $ parse raw
    byNumber :: (Aeson.FromJSON b) => (b -> Parser a) -> Value -> Parser (Map ForgeNumber a)
    byNumber f = withObject "by number" $ \o ->
        fmap Map.fromList $ traverse entry $ KeyMap.toList o
      where
        entry (k, v) = do
            n <- maybe (fail $ "not a number: " <> Key.toString k) pure $ readMaybe $ Key.toString k
            a <- Aeson.parseJSON v >>= f
            pure (ForgeNumber n, a)


-- | @timeline:N@, @review:N@ or @line:N@.
renderKey :: SeenKey -> Text
renderKey = \case
    SeenTimeline i -> "timeline:" <> tshow i.unTimelineId
    SeenReview i -> "review:" <> tshow i.unReviewId
    SeenLine i -> "line:" <> tshow i.unReviewCommentId
  where
    tshow = T.pack . show


parseKey :: Text -> Parser SeenKey
parseKey raw = case T.splitOn ":" raw of
    [kind, digits] | Just n <- readMaybe (T.unpack digits) -> case kind of
        "timeline" -> pure $ SeenTimeline $ TimelineId n
        "review" -> pure $ SeenReview $ ReviewId n
        "line" -> pure $ SeenLine $ ReviewCommentId n
        _ -> bad
    _ -> bad
  where
    bad = fail $ "seen: not a key: " <> show raw


-- | @$XDG_STATE_HOME/larp-tools/watch-<host id>.json@.
stateFilePath :: HostId -> IO FilePath
stateFilePath host = getXdgDirectory XdgState $ "larp-tools/watch-" <> T.unpack host.unHostId <> ".json"


-- | The state in the file; 'emptyState' when there is no file.
loadState :: FilePath -> IO (Either Text WatchState)
loadState path = do
    exists <- doesFileExist path
    if not exists
        then pure $ Right emptyState
        else
            try (LBS.readFile path) >>= \case
                Left (e :: IOException) -> pure $ Left $ T.pack path <> ": " <> describeIOProblem (ioProblem e)
                Right raw -> pure $ either (Left . ((T.pack path <> ": ") <>)) Right $ decodeState raw


-- | Write the state whole: to a temporary file beside it, then renamed
-- over it, so a reader never sees half a file.
saveState :: FilePath -> WatchState -> IO (Either Text ())
saveState path state = do
    result <- try $ do
        createDirectoryIfMissing True $ takeDirectory path
        LBS.writeFile temporary $ encodeState state
        renameFile temporary path
    pure $ either (\(e :: IOException) -> Left $ T.pack path <> ": " <> describeIOProblem (ioProblem e)) Right result
  where
    temporary = path <> ".new"
