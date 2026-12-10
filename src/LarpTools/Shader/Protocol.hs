{- | The lines the @shader-info@ adapter prints (@rust/ab-protocol/src/info.rs@
writes them): JSON objects, one per line, each with its @type@. A run is
@hello@ first, then a @program@ or @missing@ per program asked for, then
@done@. Every object is read with exactly its fields: an unknown field or
type, a missing one, or a value of another shape fails the run by name, so
the two sides cannot drift apart unseen. Both sides are tested on
@rust/ab-protocol/fixtures/shader-info.jsonl@.
-}
module LarpTools.Shader.Protocol
    ( protocolVersion
    , ProgramHash
    , mkProgramHash
    , renderProgramHash
    , Stage (..)
    , stageWord
    , StageLimits (..)
    , Hello (..)
    , Count (..)
    , CapKind (..)
    , LoopFact (..)
    , Loops (..)
    , Translation (..)
    , Replaced (..)
    , RuleHit (..)
    , ProgramInfo (..)
    , Message (..)
    , MessageKind (..)
    , messageKind
    , decodeMessage
    , encodeMessage
    , AdapterRun (..)
    , ProtocolError (..)
    , describeProtocolError
    , decodeRun
    , programFields
    , resultJson
    , translationJson
    , settingsJson
    ) where

import Control.Monad (unless, when)
import Data.Aeson (FromJSON (..), Object, ToJSON (..), Value (..), object, withObject, withText, (.:), (.=))
import Data.Aeson.Types (Pair, Parser, parseEither)
import Data.ByteString (ByteString)
import Data.Char (isDigit)
import Data.List (sort)
import Data.Text (Text)
import Numeric.Natural (Natural)

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T

import LarpTools.Shader.Settings (Settings (..), Vendor (..), Wave (..))


-- | The version this side reads; @hello@ must say it.
protocolVersion :: Natural
protocolVersion = 1


-- | A program's hash: the first 16 hex digits (lower case) of the BLAKE3
-- of its container, as larp's logs name it.
newtype ProgramHash = ProgramHash Text
    deriving stock (Eq, Ord, Show)


-- | Sixteen lower-case hex digits; upper case is taken and lowered.
mkProgramHash :: Text -> Either Text ProgramHash
mkProgramHash raw
    | T.length t == 16 && T.all (\c -> isDigit c || c `elem` ['a' .. 'f']) t = Right $ ProgramHash t
    | otherwise = Left $ "not a program hash (16 hex digits): " <> raw
  where
    t = T.toLower raw


renderProgramHash :: ProgramHash -> Text
renderProgramHash (ProgramHash t) = t


-- | The stage of the program the game translates of a container.
data Stage = Vertex | Pixel | Compute | Mesh | NoStage
    deriving stock (Eq, Ord, Show, Enum, Bounded)


-- | As the adapter and the replacements' file names spell it.
stageWord :: Stage -> Text
stageWord = \case
    Vertex -> "vertex"
    Pixel -> "pixel"
    Compute -> "compute"
    Mesh -> "mesh"
    NoStage -> "none"


-- | A loop's cut-off per stage in the revision.
data StageLimits = StageLimits
    { pixel :: Natural
    , vertexMesh :: Natural
    , compute :: Natural
    }
    deriving stock (Eq, Show)


-- | The first line: what the revision's translator does, and the
-- settings it took.
data Hello = Hello
    { limits :: StageLimits
    , loopBudget :: Maybe Natural
    -- ^ The loop budget, if the revision has one.
    , countedLoops :: Bool
    -- ^ Whether loops that count to a literal keep their own count.
    , settings :: Settings
    }
    deriving stock (Eq, Show)


-- | A count that may have stopped at the adapter's largest number.
data Count = Count
    { value :: Natural
    , saturated :: Bool
    }
    deriving stock (Eq, Show)


-- | What caps a loop.
data CapKind
    = -- | It counts to a literal: the passes its code states.
      ByCount
    | -- | The iteration limit for the stage.
      ByLimit
    deriving stock (Eq, Show)


-- | One loop.
data LoopFact = LoopFact
    { header :: Natural
    -- ^ The header's block in the translator's IR.
    , offset :: Natural
    -- ^ The console code offset the header starts at.
    , cap :: Natural
    , cappedBy :: CapKind
    , depth :: Natural
    , parent :: Maybe Natural
    -- ^ The header of the innermost loop around it.
    , blocks :: Natural
    , chain :: Count
    -- ^ The passes its header takes with every loop at its cap: its cap
    -- times those of the loops around it.
    }
    deriving stock (Eq, Show)


-- | A program's loops.
data Loops = Loops
    { each :: [LoopFact]
    , worstCase :: Count
    -- ^ The largest product of caps along a chain of nested loops.
    , allLoops :: Count
    -- ^ Every loop's chain product, summed.
    , budgeted :: Maybe Bool
    -- ^ Whether the loop budget applies ('Nothing': the revision has none).
    }
    deriving stock (Eq, Show)


-- | What the translation made.
data Translation = Translation
    { dxilSha256 :: Text
    , dxilBytes :: Natural
    }
    deriving stock (Eq, Show)


-- | The revision's replacement shader for a program.
data Replaced = Replaced
    { file :: Text
    , views :: Bool
    , interface :: Bool
    }
    deriving stock (Eq, Show)


-- | A rule table by hash that names the program, and the rule where the
-- table says one.
data RuleHit = RuleHit
    { table :: Text
    , rule :: Maybe Text
    }
    deriving stock (Eq, Show)


-- | One program.
data ProgramInfo = ProgramInfo
    { hash :: ProgramHash
    , names :: [Text]
    , stage :: Stage
    , replaced :: Maybe Replaced
    , rules :: [RuleHit]
    , loops :: Either Text Loops
    -- ^ Why its loops could not be read, or its loops.
    , translation :: Either Text Translation
    -- ^ Why it does not translate, or what it translates to.
    }
    deriving stock (Eq, Show)


-- | One line.
data Message
    = -- | With the protocol version it says.
      MsgHello Natural Hello
    | MsgProgram ProgramInfo
    | MsgMissing ProgramHash
    | -- | Programs reported, and distinct containers in the shader file.
      MsgDone Natural Natural
    deriving stock (Eq, Show)


-- | The kinds of line, for tests that need one of each.
data MessageKind = HelloKind | ProgramKind | MissingKind | DoneKind
    deriving stock (Eq, Ord, Show, Enum, Bounded)


messageKind :: Message -> MessageKind
messageKind = \case
    MsgHello _ _ -> HelloKind
    MsgProgram _ -> ProgramKind
    MsgMissing _ -> MissingKind
    MsgDone _ _ -> DoneKind


-- | One line read.
decodeMessage :: ByteString -> Either Text Message
decodeMessage line = either (Left . T.pack) Right $ Aeson.eitherDecodeStrict line >>= parseEither message


-- | The line for a message (keys in aeson's order; the adapter's order is
-- its own).
encodeMessage :: Message -> ByteString
encodeMessage = LBS.toStrict . Aeson.encode . messageValue


------------------------------------------------------------------------
-- Reading

-- | An object with exactly these keys.
exactly :: String -> [Text] -> (Object -> Parser a) -> Value -> Parser a
exactly what keys parse = withObject what $ \o -> do
    let extra = filter (`notElem` keys) $ map Key.toText $ KeyMap.keys o
    unless (null extra) $ fail $ what <> ": unknown field " <> T.unpack (T.intercalate ", " $ sort extra)
    parse o


field :: (FromJSON a) => Object -> Text -> Parser a
field o = (o .:) . Key.fromText


message :: Value -> Parser Message
message = withObject "line" $ \o -> do
    kind <- o .: "type"
    case kind :: Text of
        "hello" -> exactly "hello" ["type", "protocol", "adapter", "limits", "loop_budget", "counted_loops", "settings"] hello (Object o)
        "program" -> MsgProgram <$> exactly "program" ["type", "hash", "names", "stage", "replaced", "rules", "loops", "translation"] program (Object o)
        "missing" -> exactly "missing" ["type", "hash"] (\m -> MsgMissing <$> (field m "hash" >>= hashValue)) (Object o)
        "done" -> exactly "done" ["type", "programs", "containers"] (\m -> MsgDone <$> field m "programs" <*> field m "containers") (Object o)
        other -> fail $ "unknown type " <> T.unpack other
  where
    hello o = do
        adapter <- field o "adapter"
        when (adapter /= ("shader-info" :: Text)) $ fail $ "hello from another adapter: " <> T.unpack adapter
        version <- field o "protocol"
        limits <- field o "limits" >>= exactly "limits" ["pixel", "vertex_mesh", "compute"] (\l -> StageLimits <$> field l "pixel" <*> field l "vertex_mesh" <*> field l "compute")
        loopBudget <- field o "loop_budget"
        countedLoops <- field o "counted_loops"
        settings <- field o "settings" >>= settingsValue
        pure $ MsgHello version Hello {limits, loopBudget, countedLoops, settings}
    program o = do
        hash <- field o "hash" >>= hashValue
        names <- field o "names"
        stage <- field o "stage" >>= stageValue
        replaced <- field o "replaced" >>= traverse (exactly "replaced" ["file", "views", "interface"] $ \r -> Replaced <$> field r "file" <*> field r "views" <*> field r "interface")
        rules <- field o "rules" >>= traverse (exactly "rule" ["table", "rule"] $ \r -> RuleHit <$> field r "table" <*> field r "rule")
        loops <- field o "loops" >>= result "loops" loopsValue
        translation <- field o "translation" >>= result "translation" (exactly "translation" ["dxil_sha256", "dxil_bytes"] $ \t -> Translation <$> field t "dxil_sha256" <*> field t "dxil_bytes")
        pure ProgramInfo {hash, names, stage, replaced, rules, loops, translation}
    loopsValue = exactly "loops" ["loops", "worst_case", "all_loops", "budgeted"] $ \l ->
        Loops
            <$> (field l "loops" >>= traverse loopValue)
            <*> (field l "worst_case" >>= countValue)
            <*> (field l "all_loops" >>= countValue)
            <*> field l "budgeted"
    loopValue = exactly "loop" ["header", "offset", "cap", "capped_by", "depth", "parent", "blocks", "chain"] $ \f ->
        LoopFact
            <$> field f "header"
            <*> field f "offset"
            <*> field f "cap"
            <*> (field f "capped_by" >>= capValue)
            <*> field f "depth"
            <*> field f "parent"
            <*> field f "blocks"
            <*> (field f "chain" >>= countValue)
    countValue = exactly "count" ["value", "saturated"] $ \c -> Count <$> field c "value" <*> field c "saturated"
    capValue = withText "capped_by" $ \case
        "count" -> pure ByCount
        "limit" -> pure ByLimit
        other -> fail $ "capped_by: unknown " <> T.unpack other
    -- {"ok": value} or {"error": text}
    result what ok = withObject what $ \o -> case map Key.toText (KeyMap.keys o) of
        ["ok"] -> Right <$> (field o "ok" >>= ok)
        ["error"] -> Left <$> field o "error"
        other -> fail $ what <> ": ok or error, not " <> show other
    hashValue = withText "hash" $ either (fail . T.unpack) pure . mkProgramHash
    stageValue = withText "stage" $ \t -> case [s | s <- [minBound .. maxBound], stageWord s == t] of
        [s] -> pure s
        _ -> fail $ "unknown stage " <> T.unpack t


settingsValue :: Value -> Parser Settings
settingsValue = exactly "settings" ["wave", "vendor", "single_return", "point_loads", "loop_exit", "join_edges"] $ \s -> do
    wave <-
        field s "wave" >>= \case
            (32 :: Natural) -> pure Wave32
            64 -> pure Wave64
            n -> fail $ "wave " <> show n
    vendor <-
        field s "vendor" >>= \case
            ("nvidia" :: Text) -> pure Nvidia
            "amd" -> pure Amd
            "other" -> pure OtherVendor
            v -> fail $ "unknown vendor " <> T.unpack v
    Settings wave vendor <$> field s "single_return" <*> field s "point_loads" <*> field s "loop_exit" <*> field s "join_edges"


------------------------------------------------------------------------
-- Writing (for tests and fakes: the adapter writes the real lines)

messageValue :: Message -> Value
messageValue = \case
    MsgHello version h ->
        object
            [ "type" .= ("hello" :: Text)
            , "protocol" .= version
            , "adapter" .= ("shader-info" :: Text)
            , "limits" .= object ["pixel" .= h.limits.pixel, "vertex_mesh" .= h.limits.vertexMesh, "compute" .= h.limits.compute]
            , "loop_budget" .= h.loopBudget
            , "counted_loops" .= h.countedLoops
            , "settings" .= settingsJson h.settings
            ]
    MsgProgram p -> object $ ("type" .= ("program" :: Text)) : programFields p
    MsgMissing h -> object ["type" .= ("missing" :: Text), "hash" .= renderProgramHash h]
    MsgDone programs containers -> object ["type" .= ("done" :: Text), "programs" .= programs, "containers" .= containers]


-- | A program's fields as its line has them (without the type).
programFields :: ProgramInfo -> [Pair]
programFields p =
    [ "hash" .= renderProgramHash p.hash
    , "names" .= p.names
    , "stage" .= stageWord p.stage
    , "replaced" .= fmap (\r -> object ["file" .= r.file, "views" .= r.views, "interface" .= r.interface]) p.replaced
    , "rules" .= map (\r -> object ["table" .= r.table, "rule" .= r.rule]) p.rules
    , "loops" .= resultJson loopsJson p.loops
    , "translation" .= resultJson translationJson p.translation
    ]
  where
    loopsJson l =
        object
            [ "loops" .= map loopJson l.each
            , "worst_case" .= countJson l.worstCase
            , "all_loops" .= countJson l.allLoops
            , "budgeted" .= l.budgeted
            ]
    loopJson f =
        object
            [ "header" .= f.header
            , "offset" .= f.offset
            , "cap" .= f.cap
            , "capped_by" .= (case f.cappedBy of ByCount -> "count"; ByLimit -> "limit" :: Text)
            , "depth" .= f.depth
            , "parent" .= f.parent
            , "blocks" .= f.blocks
            , "chain" .= countJson f.chain
            ]
    countJson c = object ["value" .= c.value, "saturated" .= c.saturated]


-- | @{"ok": VALUE}@ or @{"error": TEXT}@.
resultJson :: (a -> Value) -> Either Text a -> Value
resultJson ok = either (\e -> object ["error" .= e]) (\v -> object ["ok" .= ok v])


translationJson :: Translation -> Value
translationJson t = object ["dxil_sha256" .= t.dxilSha256, "dxil_bytes" .= t.dxilBytes]


-- | The settings as @hello@ writes them.
settingsJson :: Settings -> Value
settingsJson s =
    object
        [ "wave" .= (case s.wave of Wave32 -> 32; Wave64 -> 64 :: Int)
        , "vendor" .= (case s.vendor of Nvidia -> "nvidia"; Amd -> "amd"; OtherVendor -> "other" :: Text)
        , "single_return" .= s.singleReturn
        , "point_loads" .= s.pointLoads
        , "loop_exit" .= s.loopExit
        , "join_edges" .= s.joinEdges
        ]


instance ToJSON Stage where
    toJSON = toJSON . stageWord


------------------------------------------------------------------------
-- A whole run

-- | A complete run of the adapter, read.
data AdapterRun = AdapterRun
    { hello :: Hello
    , programs :: [ProgramInfo]
    , missing :: [ProgramHash]
    , containers :: Natural
    }
    deriving stock (Eq, Show)


-- | Why a run's lines are not a complete run.
data ProtocolError
    = -- | A line (counted from 1) that does not read, and why.
      BadLine Int Text
    | NoLines
    | -- | The first line is not @hello@.
      NoHello
    | -- | @hello@ says another version.
      OtherVersion Natural
    | -- | A second @hello@, at this line.
      HelloAgain Int
    | -- | No @done@: the adapter stopped before the end.
      NoDone
    | -- | Lines after @done@, from this one.
      AfterDone Int
    | -- | @done@ counts other than the lines: (said, seen).
      CountsDiffer Natural Natural
    deriving stock (Eq, Show)


describeProtocolError :: ProtocolError -> Text
describeProtocolError = \case
    BadLine n why -> "the adapter's line " <> tshow n <> " does not read: " <> why
    NoLines -> "the adapter printed nothing"
    NoHello -> "the adapter's first line is not its hello"
    OtherVersion v -> "the adapter speaks protocol " <> tshow v <> "; this tool reads " <> tshow protocolVersion
    HelloAgain n -> "the adapter said hello again at line " <> tshow n
    NoDone -> "the adapter stopped before its last line (no done)"
    AfterDone n -> "the adapter printed more after done, from line " <> tshow n
    CountsDiffer said seen -> "the adapter's done counts " <> tshow said <> " programs, its lines " <> tshow seen
  where
    tshow :: (Show a) => a -> Text
    tshow = T.pack . show


-- | A run from its lines (a carriage return before each line break is
-- dropped, as a Windows build would write it; blank lines are skipped).
decodeRun :: [ByteString] -> Either ProtocolError AdapterRun
decodeRun raw = do
    messages <- traverse decodeAt $ filter (not . BS.null . snd) $ zip [1 ..] $ map stripCr raw
    case messages of
        [] -> Left NoLines
        (_, MsgHello version hello) : rest -> do
            when (version /= protocolVersion) $ Left $ OtherVersion version
            body rest hello [] []
        _ -> Left NoHello
  where
    stripCr line = case BS.unsnoc line of
        Just (start, 13) -> start
        _ -> line
    decodeAt (n, line) = either (Left . BadLine n) (Right . (n,)) $ decodeMessage line
    body rest hello programs missing = case rest of
        [] -> Left NoDone
        (n, MsgHello _ _) : _ -> Left $ HelloAgain n
        (_, MsgProgram p) : more -> body more hello (p : programs) missing
        (_, MsgMissing h) : more -> body more hello programs (h : missing)
        (_, MsgDone said containers) : more -> do
            case more of
                (n, _) : _ -> Left $ AfterDone n
                [] -> pure ()
            let seen = fromIntegral $ length programs
            when (said /= seen) $ Left $ CountsDiffer said seen
            pure AdapterRun {hello, programs = reverse programs, missing = reverse missing, containers}
