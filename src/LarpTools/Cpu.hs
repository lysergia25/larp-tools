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
    ( GameState (..)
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
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import GHC.Conc (getNumProcessors)
import Numeric.Natural (Natural)
import System.Exit (ExitCode (..))
import System.Process.Typed (nullStream, proc, readProcess, setStdin)

import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Cpu.CoreChoice (CoreChoice (..), CpuSet, cpuCount, cpusBelow, parseCpuSet, renderCpuSet)
import LarpTools.IOProblem (describeIOProblem, ioProblem)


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
    size = cpuCount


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
                Left (e :: IOException) -> pure $ GameUnknown $ "the game check did not run: " <> describeIOProblem (ioProblem e)
                Right (ExitSuccess, _, _) -> pure GameRuns
                Right (ExitFailure 1, _, _) -> pure GameIdle
                Right (ExitFailure code, _, _) -> pure $ GameUnknown $ "the game check exited " <> T.pack (show code)
    AskCpus -> liftIO $ do
        n <- getNumProcessors
        atom <- try (T.readFile "/sys/devices/cpu_atom/cpus")
        let online = cpusBelow $ fromIntegral n
            efficient = case atom of
                Left (_ :: IOException) -> Nothing
                Right text -> either (const Nothing) Just $ parseCpuSet text
        pure Cpus {online, efficient}
