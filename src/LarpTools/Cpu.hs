{-# LANGUAGE TypeFamilies #-}

{- | Where the tool's parallel work runs: the one CPU policy. The owner
may be playing; while the game runs, heavy work keeps to the efficiency
cores at the lowest priority, and takes every core otherwise. @--cores@
(and the config's @[cpu] default@) say otherwise: @auto@ (the policy),
@all@, @e@ (the efficiency cores, lowest priority), or a list of CPUs
such as @0-7,16@.

'decidePlacement' decides, purely, from the choice, whether the game runs
and the machine's CPUs; 'placeCommand' wraps a program in @taskset@ and
@nice@ for it. The 'Machine' effect asks the machine: the game check (a
program named by the config that exits 0 while the game runs, 1 when it
does not) and the CPUs (@/sys/devices/cpu_atom/cpus@ lists the efficiency
cores of a hybrid Intel CPU).
-}
module LarpTools.Cpu
    ( CoreChoice (..)
    , parseCoreChoice
    , renderCoreChoice
    , CpuSet
    , parseCpuSet
    , renderCpuSet
    , GameState (..)
    , Cpus (..)
    , Placement (..)
    , Why (..)
    , decidePlacement
    , placeCommand
    , describePlacement
    , Machine (..)
    , gameState
    , machineCpus
    , runMachineIO
    ) where

import Control.Exception (IOException, try)
import Data.Char (isDigit)
import Data.List (nub, sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import GHC.Conc (getNumProcessors)
import Numeric.Natural (Natural)
import System.Exit (ExitCode (..))
import System.Process.Typed (nullStream, proc, readProcess, setStdin)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.IO qualified as T


-- | Which CPUs to take.
data CoreChoice
    = -- | The policy: the efficiency cores at the lowest priority while the
      -- game runs (or when that cannot be told), every core otherwise.
      AutoCores
    | AllCores
    | -- | The efficiency cores, at the lowest priority.
      EfficiencyCores
    | -- | These CPUs, at the normal priority.
      TheseCpus CpuSet
    deriving stock (Eq, Show)


-- | CPU numbers, sorted, each once.
newtype CpuSet = CpuSet (NonEmpty Natural)
    deriving stock (Eq, Show)


-- | @auto@, @all@, @e@, or a CPU list.
parseCoreChoice :: Text -> Either Text CoreChoice
parseCoreChoice = \case
    "auto" -> Right AutoCores
    "all" -> Right AllCores
    "e" -> Right EfficiencyCores
    other -> either (Left . (("auto, all, e or a CPU list such as 0-7,16, not " <> other <> ": ") <>)) (Right . TheseCpus) $ parseCpuSet other


-- | As 'parseCoreChoice' reads it.
renderCoreChoice :: CoreChoice -> Text
renderCoreChoice = \case
    AutoCores -> "auto"
    AllCores -> "all"
    EfficiencyCores -> "e"
    TheseCpus set -> renderCpuSet set


-- | A list as @taskset -c@ and sysfs write it: numbers and ranges
-- (@16-31@), separated by commas.
parseCpuSet :: Text -> Either Text CpuSet
parseCpuSet raw = do
    parts <- traverse part $ T.splitOn "," $ T.strip raw
    case NE.nonEmpty $ nub $ sort $ concat parts of
        Just set -> Right $ CpuSet set
        Nothing -> Left "no CPU"
  where
    part p = case T.splitOn "-" p of
        [n] -> pure <$> number n
        [a, b] -> do
            (lo, hi) <- (,) <$> number a <*> number b
            if lo <= hi then Right [lo .. hi] else Left $ "a range from high to low: " <> p
        _ -> Left $ "not a CPU or a range: " <> p
    number t
        | not (T.null t) && T.all isDigit t && T.length t <= 5 = Right $ read $ T.unpack t
        | otherwise = Left $ "not a CPU number: " <> t


-- | Ranges where the numbers run on: @0-7,16,18-19@.
renderCpuSet :: CpuSet -> Text
renderCpuSet (CpuSet set) = T.intercalate "," $ map range $ runs $ NE.toList set
  where
    runs = foldr step []
    step n ((lo, hi) : rest) | n + 1 == lo = (n, hi) : rest
    step n acc = (n, n) : acc
    range (lo, hi)
        | lo == hi = tshow lo
        | otherwise = tshow lo <> "-" <> tshow hi
    tshow = T.pack . show


-- | Whether the game runs, as the configured check says.
data GameState
    = GameRuns
    | GameIdle
    | -- | The check is not configured, could not run or said neither: why.
      GameUnknown Text
    deriving stock (Eq, Show)


-- | The machine's CPUs.
data Cpus = Cpus
    { online :: CpuSet
    , efficient :: Maybe CpuSet
    -- ^ The efficiency cores, on a CPU that has two kinds.
    }
    deriving stock (Eq, Show)


-- | Where a command runs, and why there.
data Placement = Placement
    { cpus :: Maybe CpuSet
    -- ^ 'Nothing': wherever the system puts it.
    , niceness :: Maybe Natural
    , jobs :: Natural
    -- ^ How many threads to run: one per CPU taken.
    , why :: Why
    }
    deriving stock (Eq, Show)


-- | What decided a placement.
data Why
    = -- | @--cores@ (or the config's default) named the CPUs.
      Asked
    | -- | The policy, while the game runs.
      ForTheGame
    | -- | The policy, when the game check could not tell: why.
      Unknown Text
    | -- | The policy, with the game not running.
      NoGame
    deriving stock (Eq, Show)


-- | The lowest priority.
lowest :: Natural
lowest = 19


-- | The placement for a choice: see 'CoreChoice'. Without efficiency
-- cores, the cores that would be theirs are every core, at the lowest
-- priority.
decidePlacement :: CoreChoice -> GameState -> Cpus -> Placement
decidePlacement choice game machine = case choice of
    AllCores -> everything Asked
    EfficiencyCores -> efficiency Asked
    TheseCpus set -> Placement {cpus = Just set, niceness = Nothing, jobs = size set, why = Asked}
    AutoCores -> case game of
        GameRuns -> efficiency ForTheGame
        GameUnknown reason -> efficiency $ Unknown reason
        GameIdle -> everything NoGame
  where
    everything why = Placement {cpus = Nothing, niceness = Nothing, jobs = size machine.online, why}
    efficiency why = case machine.efficient of
        Just set -> Placement {cpus = Just set, niceness = Just lowest, jobs = size set, why}
        Nothing -> Placement {cpus = Nothing, niceness = Just lowest, jobs = size machine.online, why}
    size (CpuSet set) = fromIntegral $ length set


-- | The program and arguments that run a command so placed:
-- @nice -n N taskset -c LIST PROGRAM ARGS...@, each part only when the
-- placement has it.
placeCommand :: Placement -> FilePath -> [String] -> (FilePath, [String])
placeCommand placement program args = case nice <> pin of
    first : rest -> (first, rest <> (program : args))
    [] -> (program, args)
  where
    nice = maybe [] (\n -> ["nice", "-n", show n]) placement.niceness
    pin = maybe [] (\set -> ["taskset", "-c", T.unpack $ renderCpuSet set]) placement.cpus


-- | One line for a person: @CPUs 16-31 at nice 19, 16 jobs (the game is
-- running)@.
describePlacement :: Placement -> Text
describePlacement p =
    T.concat
        [ maybe "every CPU" (("CPUs " <>) . renderCpuSet) p.cpus
        , maybe "" (\n -> " at nice " <> T.pack (show n)) p.niceness
        , ", " <> T.pack (show p.jobs) <> " jobs"
        , case p.why of
            Asked -> " (as asked)"
            ForTheGame -> " (the game is running)"
            Unknown reason -> " (" <> reason <> ")"
            NoGame -> " (the game is not running)"
        ]


-- | What the machine says.
data Machine :: Effect where
    AskGame :: Machine m GameState
    AskCpus :: Machine m Cpus


type instance DispatchOf Machine = Dynamic


-- | Whether the game runs.
gameState :: (Machine :> es) => Eff es GameState
gameState = send AskGame


-- | The machine's CPUs.
machineCpus :: (Machine :> es) => Eff es Cpus
machineCpus = send AskCpus


-- | The machine itself: the game check is the program given (none: the
-- state is unknown), run without input; the CPUs are the processor count
-- and the kernel's list of efficiency cores.
runMachineIO :: (IOE :> es) => Maybe FilePath -> Eff (Machine : es) a -> Eff es a
runMachineIO check = interpret_ $ \case
    AskGame -> liftIO $ case check of
        Nothing -> pure $ GameUnknown "no [cpu] game-running check in the config"
        Just program ->
            try (readProcess $ setStdin nullStream $ proc program []) >>= \case
                Left (e :: IOException) -> pure $ GameUnknown $ "the game check did not run: " <> T.pack (show e)
                Right (ExitSuccess, _, _) -> pure GameRuns
                Right (ExitFailure 1, _, _) -> pure GameIdle
                Right (ExitFailure code, _, _) -> pure $ GameUnknown $ "the game check exited " <> T.pack (show code)
    AskCpus -> liftIO $ do
        n <- getNumProcessors
        atom <- try (T.readFile "/sys/devices/cpu_atom/cpus")
        let online = CpuSet $ 0 :| [1 .. fromIntegral (max 1 n) - 1]
            efficient = case atom of
                Left (_ :: IOException) -> Nothing
                Right text -> either (const Nothing) Just $ parseCpuSet text
        pure Cpus {online, efficient}
