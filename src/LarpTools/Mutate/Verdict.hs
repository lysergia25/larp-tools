{- | What a mutation run decides, purely: the steps a copy runs, what each
step's result makes of a mutant (killed, survived, did not compile, timed
out, broken), the baseline's verdict, the defaults for the timeout and the
number of mutants at a time, and the exit code, a function of the verdicts
alone.
-}
module LarpTools.Mutate.Verdict
    ( -- * Steps
      StepKind (..)
    , renderStepKind
    , Step (..)
    , copySteps
    , StepExit (..)
    , StepResult (..)
    , StepRecord (..)
    , stepPassed
    , remaining

      -- * Verdicts
    , Verdict (..)
    , renderVerdict
    , verdictKilled
    , classify
    , Baseline (..)
    , judgeBaseline

      -- * The run
    , MutantResult (..)
    , Report (..)
    , Outcome (..)
    , verdictsExitCode
    , outcomeExitCode
    , defaultTimeout
    , defaultJobs
    ) where

import Data.List (nub)
import Data.Text (Text)
import Numeric.Natural (Natural)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import LarpTools.Cpu (Placement (..))
import LarpTools.Mutate.Plan
    ( Argv
    , Expect (..)
    , Mutant (..)
    , Plan (..)
    , Refusal
    , TestName (..)
    , namedTestArgv
    , renderArgv
    )


-- | What a step is for.
data StepKind
    = SetupStep
    | BuildStep
    | TestStep
    | -- | One named test, alone.
      NamedTestStep TestName
    deriving stock (Eq, Show)


renderStepKind :: StepKind -> Text
renderStepKind = \case
    SetupStep -> "setup"
    BuildStep -> "build"
    TestStep -> "test"
    NamedTestStep (TestName n) -> "test " <> n


-- | A command a copy runs.
data Step = Step
    { kind :: StepKind
    , argv :: Argv
    }
    deriving stock (Eq, Show)


-- | A copy's steps, in order: setup, build, then the test command, or
-- for a mutant expecting a named test, that test alone. The baseline
-- ('Nothing') runs the test command and then every named test the plan's
-- mutants expect, so that each is seen to pass unmutated.
copySteps :: Plan -> Maybe Mutant -> [Step]
copySteps plan target =
    map (Step SetupStep) plan.setup
        <> maybe [] (pure . Step BuildStep) plan.build
        <> case target of
            Nothing -> Step TestStep plan.test : named (nub [n | m <- NE.toList plan.mutants, ExpectTestFails n <- [m.expect]])
            Just m -> case m.expect of
                ExpectKilled -> [Step TestStep plan.test]
                ExpectTestFails n -> named [n]
  where
    named names = [Step (NamedTestStep n) (namedTestArgv t n) | Just t <- [plan.testOne], n <- names]


-- | How a step ended.
data StepExit
    = Exited Int
    | -- | Stopped at the time limit (its processes killed).
      TimedOut
    | -- | It could not be started: why.
      CouldNotStart Text
    deriving stock (Eq, Show)


-- | A step's end, its time, the last lines of its output and where all
-- of it is.
data StepResult = StepResult
    { exit :: StepExit
    , seconds :: Double
    , outputTail :: [Text]
    , logFile :: FilePath
    }
    deriving stock (Eq, Show)


-- | A step that ran, with its result.
data StepRecord = StepRecord
    { step :: Step
    , result :: StepResult
    }
    deriving stock (Eq, Show)


stepPassed :: StepResult -> Bool
stepPassed r = r.exit == Exited 0


-- | Of a time limit in seconds, what the steps so far leave.
remaining :: Double -> [StepRecord] -> Double
remaining limit done = limit - sum [r.result.seconds | r <- done]


-- | What became of a mutant.
data Verdict
    = -- | The tests failed (or the expected test did).
      Killed
    | -- | The tests passed: they did not notice the edit.
      Survived
    | -- | The build failed, so no test ran.
      NoCompile
    | -- | A step ran past the time limit.
      StepTimedOut StepKind
    | -- | Its edit could not be applied.
      Refused Refusal
    | -- | The copy, the edit, or a setup step failed: not about the tests.
      Broken Text
    deriving stock (Eq, Show)


-- | A short word for the table: bad results shout.
renderVerdict :: Verdict -> Text
renderVerdict = \case
    Killed -> "killed"
    Survived -> "SURVIVED"
    NoCompile -> "NO COMPILE"
    StepTimedOut _ -> "TIMED OUT"
    Refused _ -> "REFUSED"
    Broken _ -> "BROKEN"


verdictKilled :: Verdict -> Bool
verdictKilled = (== Killed)


-- | A mutant's verdict from the steps it ran (they stop at the first that
-- does not pass): a test failing is a kill, the build failing is no
-- compile, a timeout is a timeout, a setup failing or a program that
-- could not start is broken, and every step passing is a survivor.
classify :: [StepRecord] -> Verdict
classify records = case [r | r <- records, not (stepPassed r.result)] of
    [] -> Survived
    r : _ -> case (r.step.kind, r.result.exit) of
        (k, TimedOut) -> StepTimedOut k
        (k, CouldNotStart why) -> Broken $ renderStepKind k <> " could not start: " <> why
        (SetupStep, Exited code) -> Broken $ "setup " <> renderArgv r.step.argv <> " exited " <> T.pack (show code)
        (BuildStep, Exited _) -> NoCompile
        (TestStep, Exited _) -> Killed
        (NamedTestStep _, Exited _) -> Killed


-- | The unmutated copy's verdict.
data Baseline
    = BaselinePassed Double
    | -- | The first step that did not pass.
      BaselineFailed StepRecord
    deriving stock (Eq, Show)


-- | Every step must pass; its time is the steps' total.
judgeBaseline :: [StepRecord] -> Baseline
judgeBaseline records = case [r | r <- records, not (stepPassed r.result)] of
    [] -> BaselinePassed $ sum [r.result.seconds | r <- records]
    r : _ -> BaselineFailed r


-- | One mutant's end.
data MutantResult = MutantResult
    { mutant :: Mutant
    , verdict :: Verdict
    , seconds :: Double
    , decidedBy :: Maybe StepRecord
    -- ^ The step that decided it (the last one run).
    }
    deriving stock (Eq, Show)


-- | A run that got past the baseline.
data Report = Report
    { folder :: FilePath
    , gitCopies :: Bool
    -- ^ The copies are git worktrees (else plain copies).
    , placement :: Placement
    , jobs :: Natural
    , timeout :: Natural
    , baselineSeconds :: Double
    , hasBuild :: Bool
    , results :: [MutantResult]
    , kept :: Maybe FilePath
    -- ^ With @--keep@: the folder holding the copies and logs.
    }
    deriving stock (Eq, Show)


-- | How a run ended.
data Outcome
    = -- | Some mutants cannot be applied; nothing ran.
      PlanRefused [(Mutant, Refusal)]
    | -- | The unmutated copy failed; no mutant ran. With @--keep@, the
      -- folder holding its copy and log.
      BaselineBroke (Maybe FilePath) StepRecord
    | Ran Report
    deriving stock (Eq, Show)


-- | 0 every mutant killed, 2 one was refused (a bad plan), else 1.
verdictsExitCode :: [Verdict] -> Int
verdictsExitCode verdicts
    | any isRefused verdicts = 2
    | all verdictKilled verdicts = 0
    | otherwise = 1
  where
    isRefused = \case
        Refused _ -> True
        _ -> False


-- | 0 every mutant killed (as expected), 1 one survived, did not compile,
-- timed out or broke, 2 a bad plan, 3 the baseline failed.
outcomeExitCode :: Outcome -> Int
outcomeExitCode = \case
    PlanRefused refused -> verdictsExitCode [Refused r | (_, r) <- refused]
    BaselineBroke _ _ -> 3
    Ran report -> verdictsExitCode $ map (.verdict) report.results


-- | Without @--timeout@: ten times the baseline's time and a minute,
-- whole seconds. Copies run side by side and slow each other; a loop
-- still ends.
defaultTimeout :: Double -> Natural
defaultTimeout baseline = ceiling (max 0 baseline * 10) + 60


-- | Without @--jobs@: a quarter of the placement's CPUs (a test suite
-- runs threads of its own), at least one, at most one per mutant.
defaultJobs :: Placement -> Int -> Natural
defaultJobs placement mutants = max 1 $ min (fromIntegral mutants) (placement.jobs `div` 4)
