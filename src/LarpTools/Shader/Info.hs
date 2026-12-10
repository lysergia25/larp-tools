{- | @shader info@: what a larp revision's translator makes of the title's
shader programs, from the @shader-info@ adapter built against that
revision ("LarpTools.Shader.Adapter"): each program's names and stage,
its loops with their caps, nesting and worst case, whether the loop
budget applies, the rules by hash and the replacement shader that touch
it, and a digest of its translation; with a base revision, whether the
translation changed.

Gathered through effects (where to run, the revisions, the adapters and
their lines), decided purely ('decidePlacement', 'decodeRun', the
settings check, 'assemble'), rendered apart ("LarpTools.Shader.Render").
-}
module LarpTools.Shader.Info
    ( Selection (..)
    , InfoInput (..)
    , Revision (..)
    , Side (..)
    , Change (..)
    , compareTranslations
    , ProgramReport (..)
    , InfoReport (..)
    , InfoError (..)
    , describeInfoError
    , infoErrorExitCode
    , reportExitCode
    , adapterArgs
    , assemble
    , shaderInfo
    ) where

import Control.Monad (when)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Error.Static (Error, runErrorNoCallStack, throwError)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Cpu (CoreChoice, Machine, Placement (..), decidePlacement, gameState, machineCpus)
import LarpTools.Forge.Types (Sha, renderSha)
import LarpTools.Shader.Adapter
    ( AdapterFailure
    , Prepared (..)
    , ShaderAdapter
    , describeAdapterFailure
    , prepareAdapter
    , resolveRevision
    , runAdapter
    )
import LarpTools.Shader.Protocol
    ( AdapterRun (..)
    , Hello (..)
    , ProgramHash
    , ProgramInfo (..)
    , ProtocolError
    , Translation (..)
    , decodeRun
    , describeProtocolError
    , renderProgramHash
    )
import LarpTools.Shader.Settings (Settings, renderSettings, settingsArgs)


-- | Which programs.
data Selection
    = AllPrograms
    | Programs (NonEmpty ProgramHash)
    deriving stock (Eq, Show)


-- | What @shader info@ is asked.
data InfoInput = InfoInput
    { revision :: Text
    , base :: Maybe Text
    , selection :: Selection
    , settings :: Settings
    , cores :: CoreChoice
    , shaders :: FilePath
    -- ^ The title's shader file.
    }
    deriving stock (Eq, Show)


-- | A revision as asked, and its commit.
data Revision = Revision
    { asked :: Text
    , commit :: Sha
    }
    deriving stock (Eq, Show)


-- | One revision's run.
data Side = Side
    { revision :: Revision
    , built :: Bool
    -- ^ Its adapter was built by this run.
    , run :: AdapterRun
    }
    deriving stock (Eq, Show)


-- | How a program's translation compares with the base's.
data Change
    = Unchanged
    | Changed
    | -- | It translated in the base and does not now.
      NowFails
    | -- | It did not translate in the base and does now.
      NowTranslates
    | -- | It translates in neither.
      FailsInBoth
    deriving stock (Eq, Ord, Show, Enum, Bounded)


-- | The base's translation, then the revision's.
compareTranslations :: Either Text Translation -> Either Text Translation -> Change
compareTranslations old new = case (old, new) of
    (Right a, Right b)
        | a == b -> Unchanged
        | otherwise -> Changed
    (Right _, Left _) -> NowFails
    (Left _, Right _) -> NowTranslates
    (Left _, Left _) -> FailsInBoth


-- | One program, and against the base where there is one.
data ProgramReport = ProgramReport
    { program :: ProgramInfo
    , against :: Maybe (Change, ProgramInfo)
    }
    deriving stock (Eq, Show)


-- | The answer.
data InfoReport = InfoReport
    { settings :: Settings
    , placement :: Placement
    , shaders :: FilePath
    , rev :: Side
    , base :: Maybe Side
    , programs :: [ProgramReport]
    -- ^ In the order asked; all programs by hash.
    , missing :: [ProgramHash]
    -- ^ Hashes asked for that no container in the file has.
    , everything :: Bool
    -- ^ Every program was asked for (@--all@).
    }
    deriving stock (Eq, Show)


-- | Why there is no answer.
data InfoError
    = RevisionUnknown Text AdapterFailure
    | NotBuilt Revision AdapterFailure
    | RunFailed Revision AdapterFailure
    | UnreadableRun Revision ProtocolError
    | -- | The translator took other settings than asked: (asked, took).
      SettingsNotTaken Revision Settings Settings
    deriving stock (Eq, Show)


describeInfoError :: InfoError -> Text
describeInfoError = \case
    RevisionUnknown rev failure -> "revision " <> rev <> ": " <> describeAdapterFailure failure
    NotBuilt r failure -> named r <> ": " <> describeAdapterFailure failure
    RunFailed r failure -> named r <> ": " <> describeAdapterFailure failure
    UnreadableRun r e -> named r <> ": " <> describeProtocolError e
    SettingsNotTaken r asked took ->
        named r
            <> ": the translator took other settings than asked (a revision without one of the switches): asked "
            <> renderSettings asked
            <> "; took "
            <> renderSettings took
  where
    named r = r.asked <> " (" <> T.take 8 (renderSha r.commit) <> ")"


-- | Every failure exits 1 (usage and config are the caller's 2).
infoErrorExitCode :: InfoError -> Int
infoErrorExitCode = const 1


-- | 0, or 3 when a hash asked for is in no container of the file.
reportExitCode :: InfoReport -> Int
reportExitCode report = if null report.missing then 0 else 3


-- | The adapter's arguments: the shader file, the revision's replacement
-- names, the threads, the programs and every setting.
adapterArgs :: FilePath -> Prepared -> Placement -> Selection -> Settings -> [String]
adapterArgs shaders prepared placement selection settings =
    ["--shaders", shaders, "--replacements", prepared.replacements, "--jobs", show placement.jobs]
        <> case selection of
            AllPrograms -> ["--all"]
            Programs hashes -> concat [["--hash", T.unpack $ renderProgramHash h] | h <- nub $ NE.toList hashes]
        <> settingsArgs settings


-- | Run the command: place the work, resolve and prepare each revision,
-- run its adapter, check what it says, and put the answer together.
shaderInfo :: (ShaderAdapter :> es, Machine :> es) => InfoInput -> Eff es (Either InfoError InfoReport)
shaderInfo input = runErrorNoCallStack $ do
    game <- gameState
    machine <- machineCpus
    let placement = decidePlacement input.cores game machine
    rev <- resolved input.revision
    base <- traverse resolved input.base
    revPrepared <- prepared rev placement
    basePrepared <- traverse (\b -> (b,) <$> prepared b placement) base
    revSide <- side placement rev revPrepared
    baseSide <- traverse (uncurry (side placement)) basePrepared
    pure $ assemble input placement revSide baseSide
  where
    resolved :: (ShaderAdapter :> es, Error InfoError :> es) => Text -> Eff es Revision
    resolved asked = resolveRevision asked >>= either (throwError . RevisionUnknown asked) (pure . Revision asked)
    prepared r placement = prepareAdapter r.commit placement >>= either (throwError . NotBuilt r) pure
    side placement r p = do
        lines' <- runAdapter p placement (adapterArgs input.shaders p placement input.selection input.settings) >>= either (throwError . RunFailed r) pure
        run <- either (throwError . UnreadableRun r) pure $ decodeRun lines'
        when (run.hello.settings /= input.settings) $ throwError $ SettingsNotTaken r input.settings run.hello.settings
        pure Side {revision = r, built = p.built, run}


-- | The answer from the runs: the programs in the order asked (every
-- program by hash for @--all@), each with the base's where there is one.
assemble :: InfoInput -> Placement -> Side -> Maybe Side -> InfoReport
assemble input placement rev base =
    InfoReport
        { settings = input.settings
        , placement
        , shaders = input.shaders
        , rev
        , base
        , programs = map report ordered
        , missing = rev.run.missing
        , everything = input.selection == AllPrograms
        }
  where
    byHash :: Map ProgramHash ProgramInfo
    byHash = Map.fromList [(p.hash, p) | p <- rev.run.programs]
    ordered = case input.selection of
        AllPrograms -> Map.elems byHash
        Programs hashes -> [p | h <- nub (NE.toList hashes), Just p <- [Map.lookup h byHash]]
    baseByHash = maybe Map.empty (\b -> Map.fromList [(p.hash, p) | p <- b.run.programs]) base
    report p =
        ProgramReport
            { program = p
            , against = (\old -> (compareTranslations old.translation p.translation, old)) <$> Map.lookup p.hash baseByHash
            }
