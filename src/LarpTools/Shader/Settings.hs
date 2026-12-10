{- | The translator's settings for @shader info@: what the game sets when
it makes its host device (larp-gpu's @host.rs@) and the two switches it
reads from the environment. @--settings@ names some of them
('SettingsSpec'); the rest follow from those ('resolveSettings'), by
default as the owner plays: waves of 32 lanes, NVIDIA, under Wine.
-}
module LarpTools.Shader.Settings
    ( Settings (..)
    , Wave (..)
    , Vendor (..)
    , SettingsSpec (..)
    , noOverrides
    , resolveSettings
    , parseSettingsSpec
    , renderSettingsSpec
    , renderSettings
    , settingsArgs
    , waveLanes
    , vendorWord
    ) where

import Control.Monad (foldM, when)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)

import Data.Text qualified as T


-- | The widest wave the host runs.
data Wave = Wave32 | Wave64
    deriving stock (Eq, Show, Enum, Bounded)


-- | The host GPU's vendor, as the translator is told it.
data Vendor = Nvidia | Amd | OtherVendor
    deriving stock (Eq, Show, Enum, Bounded)


-- | What the translator is set to: what the adapter is told, and what it
-- reports back from the translator.
data Settings = Settings
    { wave :: Wave
    , vendor :: Vendor
    , singleReturn :: Bool
    -- ^ One return block (the game sets it under Wine).
    , pointLoads :: Bool
    -- ^ Point samples read as texel loads (the game: under Wine on NVIDIA).
    , loopExit :: Bool
    -- ^ @LARP_LOOP_EXIT@ (by default off under Wine, on on Windows).
    , joinEdges :: Bool
    -- ^ @LARP_JOIN_EDGES@ (likewise).
    }
    deriving stock (Eq, Show)


-- | What @--settings@ names; 'Nothing' follows from the rest.
data SettingsSpec = SettingsSpec
    { specWave :: Maybe Wave
    , specVendor :: Maybe Vendor
    , specWine :: Maybe Bool
    , specSingleReturn :: Maybe Bool
    , specPointLoads :: Maybe Bool
    , specLoopExit :: Maybe Bool
    , specJoinEdges :: Maybe Bool
    }
    deriving stock (Eq, Show)


-- | Nothing named: the owner's settings.
noOverrides :: SettingsSpec
noOverrides = SettingsSpec Nothing Nothing Nothing Nothing Nothing Nothing Nothing


-- | The settings: each named one as named; waves of 32 lanes, NVIDIA and
-- Wine unless named; then as the game sets the rest on that host (single
-- return under Wine, point loads under Wine on NVIDIA, both switches off
-- under Wine and on elsewhere).
resolveSettings :: SettingsSpec -> Settings
resolveSettings s =
    Settings
        { wave = fromMaybe Wave32 s.specWave
        , vendor
        , singleReturn = fromMaybe wine s.specSingleReturn
        , pointLoads = fromMaybe (wine && vendor == Nvidia) s.specPointLoads
        , loopExit = fromMaybe (not wine) s.specLoopExit
        , joinEdges = fromMaybe (not wine) s.specJoinEdges
        }
  where
    wine = fromMaybe True s.specWine
    vendor = fromMaybe Nvidia s.specVendor


-- | @KEY=VALUE@ pairs separated by commas: @wave@ (32, 64), @vendor@
-- (nvidia, amd, other), and @wine@, @single-return@, @point-loads@,
-- @loop-exit@, @join-edges@ (on, off). A key named twice is refused.
parseSettingsSpec :: Text -> Either Text SettingsSpec
parseSettingsSpec raw
    | T.null (T.strip raw) = Left "give KEY=VALUE pairs, such as wave=64,vendor=amd"
    | otherwise = foldM pair noOverrides $ T.splitOn "," raw
  where
    pair spec item = case T.splitOn "=" (T.strip item) of
        [key, value] -> set spec (T.strip key) (T.strip value)
        _ -> Left $ "not KEY=VALUE: " <> item
    set spec key value = case key of
        "wave" -> once spec.specWave $ (\v -> spec {specWave = Just v}) <$> waveValue value
        "vendor" -> once spec.specVendor $ (\v -> spec {specVendor = Just v}) <$> vendorValue value
        "wine" -> once spec.specWine $ (\v -> spec {specWine = Just v}) <$> onOffValue value
        "single-return" -> once spec.specSingleReturn $ (\v -> spec {specSingleReturn = Just v}) <$> onOffValue value
        "point-loads" -> once spec.specPointLoads $ (\v -> spec {specPointLoads = Just v}) <$> onOffValue value
        "loop-exit" -> once spec.specLoopExit $ (\v -> spec {specLoopExit = Just v}) <$> onOffValue value
        "join-edges" -> once spec.specJoinEdges $ (\v -> spec {specJoinEdges = Just v}) <$> onOffValue value
        other -> Left $ "unknown setting " <> other <> "; known: " <> T.intercalate ", " keys
      where
        once :: Maybe a -> Either Text b -> Either Text b
        once already next = do
            when (isJust already) $ Left $ key <> " is given twice"
            either (Left . ((key <> ": ") <>)) Right next
    waveValue = \case
        "32" -> Right Wave32
        "64" -> Right Wave64
        other -> Left $ "32 or 64, not " <> other
    vendorValue = \case
        "nvidia" -> Right Nvidia
        "amd" -> Right Amd
        "other" -> Right OtherVendor
        other -> Left $ "nvidia, amd or other, not " <> other
    onOffValue = \case
        "on" -> Right True
        "off" -> Right False
        other -> Left $ "on or off, not " <> other


-- | The keys, in the order they are rendered.
keys :: [Text]
keys = ["wave", "vendor", "wine", "single-return", "point-loads", "loop-exit", "join-edges"]


-- | What 'parseSettingsSpec' reads back to the same spec; empty for
-- 'noOverrides'.
renderSettingsSpec :: SettingsSpec -> Text
renderSettingsSpec s =
    T.intercalate "," $
        concat
            [ pair "wave" (waveLanesText <$> s.specWave)
            , pair "vendor" (vendorWord <$> s.specVendor)
            , pair "wine" (onOff <$> s.specWine)
            , pair "single-return" (onOff <$> s.specSingleReturn)
            , pair "point-loads" (onOff <$> s.specPointLoads)
            , pair "loop-exit" (onOff <$> s.specLoopExit)
            , pair "join-edges" (onOff <$> s.specJoinEdges)
            ]
  where
    pair key = maybe [] (\v -> [key <> "=" <> v])
    waveLanesText = T.pack . show . waveLanes


-- | For a person: @wave 32, nvidia, single return on, point loads on,
-- LOOP_EXIT off, JOIN_EDGES off@.
renderSettings :: Settings -> Text
renderSettings s =
    T.intercalate
        ", "
        [ "wave " <> T.pack (show $ waveLanes s.wave)
        , vendorWord s.vendor
        , "single return " <> onOff s.singleReturn
        , "point loads " <> onOff s.pointLoads
        , "LOOP_EXIT " <> onOff s.loopExit
        , "JOIN_EDGES " <> onOff s.joinEdges
        ]


onOff :: Bool -> Text
onOff on = if on then "on" else "off"


-- | The adapter's arguments for the settings (every one given: the
-- adapter has no defaults).
settingsArgs :: Settings -> [String]
settingsArgs s =
    [ "--wave"
    , show $ waveLanes s.wave
    , "--vendor"
    , T.unpack $ vendorWord s.vendor
    , "--single-return"
    , T.unpack $ onOff s.singleReturn
    , "--point-loads"
    , T.unpack $ onOff s.pointLoads
    , "--loop-exit"
    , T.unpack $ onOff s.loopExit
    , "--join-edges"
    , T.unpack $ onOff s.joinEdges
    ]


-- | 32 or 64.
waveLanes :: Wave -> Int
waveLanes = \case
    Wave32 -> 32
    Wave64 -> 64


-- | @nvidia@, @amd@, @other@: as the adapter and @--settings@ spell it.
vendorWord :: Vendor -> Text
vendorWord = \case
    Nvidia -> "nvidia"
    Amd -> "amd"
    OtherVendor -> "other"
