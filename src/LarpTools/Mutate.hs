{- | @mutate@: prove that tests catch real faults. Each mutant of a plan
("LarpTools.Mutate.Plan") is one exact edit, made in a copy of the folder
of its own; the copy is built and tested, and the mutant is killed when
the tests fail. The unmutated folder runs first in a copy too (the
baseline): if it fails, no verdict would mean anything, so nothing else
runs.

Gathered through effects (the original's files, where to run, the
snapshot, copies, steps), decided purely ('applyMutant', 'copySteps',
'classify', 'judgeBaseline', 'defaultTimeout', 'defaultJobs'), rendered
apart ("LarpTools.Mutate.Render"). The original is only read.
-}
module LarpTools.Mutate
    ( MutateInput (..)
    , MutateError (..)
    , describeMutateError
    , mutateErrorExitCode
    , mutate
    , copyName
    , copyEnvironment
    ) where

import Control.Monad (unless)
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Exception (finally)
import Numeric.Natural (Natural)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import LarpTools.Cpu (Machine, decidePlacement, describePlacement, gameState, machineCpus)
import LarpTools.Cpu.CoreChoice (CoreChoice)
import LarpTools.Mutate.Plan
    ( Mutant (..)
    , Plan (..)
    , Refusal (..)
    , applyMutant
    , renderMutantId
    )
import LarpTools.Mutate.Verdict
    ( Baseline (..)
    , MutantResult (..)
    , Outcome (..)
    , Report (..)
    , StepRecord (..)
    , StepResult (..)
    , Verdict (..)
    , classify
    , copySteps
    , defaultJobs
    , defaultTimeout
    , judgeBaseline
    , remaining
    , renderVerdict
    , stepPassed
    )
import LarpTools.Mutate.Work
    ( Copy (..)
    , SnapshotFailure (..)
    , Source (..)
    , SourceKind (..)
    , Work
    , makeCopy
    , note
    , readOriginal
    , removeCopy
    , runStep
    , takeSnapshot
    , writeCopyFile
    )
import LarpTools.Pool (Pool, forEachAtOnce)


-- | What @mutate@ is asked.
data MutateInput = MutateInput
    { plan :: Plan
    , folder :: FilePath
    -- ^ The plan's folder, resolved (absolute).
    , cores :: CoreChoice
    , jobs :: Maybe Natural
    -- ^ Mutants at once, instead of 'defaultJobs'.
    , timeout :: Maybe Natural
    -- ^ Seconds per mutant (and for the baseline), instead of
    -- 'defaultTimeout'.
    , keep :: Bool
    -- ^ Leave every copy in place.
    , work :: FilePath
    -- ^ The run's own folder (copies and logs), for the report.
    }
    deriving stock (Eq, Show)


-- | Why the run could not get as far as a verdict.
data MutateError
    = -- | The plan's folder is not there.
      NoFolder FilePath
    | -- | The folder could not be read as a snapshot: why.
      SnapshotFailed Text
    | -- | The baseline's copy could not be made or edited: why.
      BaselineCopyFailed Text
    deriving stock (Eq, Show)


describeMutateError :: MutateError -> Text
describeMutateError = \case
    NoFolder folder -> T.pack folder <> " is not a folder: fix folder in the plan (it is read from the plan file's folder)"
    SnapshotFailed why -> "cannot take the folder as it is: " <> why
    BaselineCopyFailed why -> "cannot make the baseline's copy: " <> why <> " (nothing ran; fix that and run again)"


-- | 2 when the folder is not there (a bad plan), else 1.
mutateErrorExitCode :: MutateError -> Int
mutateErrorExitCode = \case
    NoFolder _ -> 2
    SnapshotFailed _ -> 1
    BaselineCopyFailed _ -> 1


-- | The copy's name: @baseline@, or the mutant's number and id.
copyName :: Maybe (Int, Mutant) -> String
copyName = \case
    Nothing -> "baseline"
    Just (i, m) -> pad (show i) <> "-" <> T.unpack (renderMutantId m.mutantId)
  where
    pad s = replicate (3 - length s) '0' <> s


-- | What a step sees besides the inherited environment: the original
-- folder, the copy's folder, and the mutant's id (@baseline@ for the
-- baseline), for setup commands that fetch caches.
copyEnvironment :: FilePath -> Copy -> Maybe Mutant -> [(String, String)]
copyEnvironment original copy target =
    [ ("MUTATE_ORIGINAL", original)
    , ("MUTATE_COPY", copy.folder)
    , ("MUTATE_ID", maybe "baseline" (T.unpack . renderMutantId . (.mutantId)) target)
    ]


-- | Run the plan: refuse a mutant that cannot be applied before anything
-- runs; the baseline; then every mutant, side by side.
mutate :: (Machine :> es, Work :> es, Pool :> es) => MutateInput -> Eff es (Either MutateError Outcome)
mutate input = do
    let mutants = NE.toList input.plan.mutants
    takeSnapshot input.folder >>= \case
        Left NoSuchFolder -> pure $ Left $ NoFolder input.folder
        Left (SnapshotRefused why) -> pure $ Left $ SnapshotFailed why
        Right source -> do
            edits <- traverse (\m -> (m,) <$> editFor m) mutants
            case [(m, r) | (m, Left r) <- edits] of
                refused@(_ : _) -> pure $ Right $ PlanRefused refused
                [] -> do
                    placement <- decidePlacement input.cores <$> gameState <*> machineCpus
                    note $ "mutate: " <> T.pack (show $ length mutants) <> " mutants of " <> T.pack input.folder <> "; " <> describePlacement placement
                    baselineRun source placement >>= \case
                        Left failure -> pure $ Left failure
                        Right records -> case judgeBaseline records of
                            BaselineFailed record -> pure $ Right $ BaselineBroke kept record
                            BaselinePassed seconds -> do
                                let limit = fromMaybe (defaultTimeout seconds) input.timeout
                                    jobs = fromMaybe (defaultJobs placement (length mutants)) input.jobs
                                note $
                                    "mutate: baseline passed in "
                                        <> T.pack (show (round seconds :: Integer))
                                        <> " s; "
                                        <> T.pack (show jobs)
                                        <> " at a time, "
                                        <> T.pack (show limit)
                                        <> " s each at most"
                                results <-
                                    forEachAtOnce jobs (zip [1 ..] [(m, e) | (m, Right e) <- edits]) $
                                        runMutant source placement limit (length mutants)
                                pure $
                                    Right $
                                        Ran
                                            Report
                                                { folder = input.folder
                                                , gitCopies = isGit source
                                                , placement
                                                , jobs
                                                , timeout = limit
                                                , baselineSeconds = seconds
                                                , hasBuild = isJust input.plan.build
                                                , results
                                                , kept
                                                }
  where
    kept = if input.keep then Just input.work else Nothing
    editFor m =
        readOriginal input.folder m.file >>= \case
            Left why -> pure $ Left $ Unreadable why
            Right bytes -> pure $ (,) <$> maybe (Left FileMissing) Right bytes <*> applyMutant m bytes
    isGit source = case source.sourceKind of
        GitSource {} -> True
        FolderSource -> False

    -- the copy, removed afterwards unless kept, whatever happens inside
    withCopy :: (Work :> es) => Source -> String -> (Copy -> Eff es a) -> Eff es (Either Text a)
    withCopy source name inside =
        makeCopy source name >>= \case
            Left why -> pure $ Left why
            Right copy -> (Right <$> inside copy) `finally` unless input.keep (removeCopy copy >>= either (note . (("mutate: could not remove " <> T.pack copy.root <> ": ") <>)) pure)

    baselineRun source placement =
        withCopy source (copyName Nothing) (\copy -> runSteps copy placement Nothing (fromIntegral <$> input.timeout)) >>= \case
            Left why -> pure $ Left $ BaselineCopyFailed why
            Right done -> pure $ Right done

    runMutant source placement limit total (i, (m, (old, new))) = do
        outcome <- withCopy source (copyName $ Just (i, m)) $ \copy ->
            writeCopyFile copy m.file old new >>= \case
                Left why -> pure $ Left why
                Right () -> Right <$> runSteps copy placement (Just m) (Just $ fromIntegral limit)
        let result = case outcome of
                Left why -> MutantResult {mutant = m, verdict = Broken why, seconds = 0, decidedBy = Nothing}
                Right (Left why) -> MutantResult {mutant = m, verdict = Broken why, seconds = 0, decidedBy = Nothing}
                Right (Right records) ->
                    MutantResult
                        { mutant = m
                        , verdict = classify records
                        , seconds = sum [r.result.seconds | r <- records]
                        , decidedBy = if null records then Nothing else Just (last records)
                        }
        note $
            "mutate: ["
                <> T.pack (show i)
                <> "/"
                <> T.pack (show total)
                <> "] "
                <> renderMutantId m.mutantId
                <> " "
                <> renderVerdict result.verdict
                <> " ("
                <> T.pack (show (round result.seconds :: Integer))
                <> " s)"
        pure result

    -- the copy's steps in order, each with what the limit leaves, until
    -- one does not pass
    runSteps copy placement target limit = go (1 :: Natural) [] (copySteps input.plan target)
      where
        go _ done [] = pure $ reverse done
        go index done (step : rest) = do
            let left = (\l -> remaining l (reverse done)) <$> limit
            result <- runStep copy placement (copyEnvironment input.folder copy target) index step left
            let record = StepRecord {step, result}
            if stepPassed result
                then go (index + 1) (record : done) rest
                else pure $ reverse (record : done)
