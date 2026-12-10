{- | @larp-tools mutate@: the plan, the run's own folder (removed
afterwards unless @--keep@), the real copies, processes and threads. The
config is optional (its @[cpu]@ table).
-}
module Console.LarpTools.Command.Mutate
    ( run
    ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, finally, try)
import Control.Monad (unless)
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Maybe (fromMaybe)
import Data.Time (UTCTime (..), getCurrentTime)
import Effectful (runEff)
import System.Directory (canonicalizePath, createDirectory, getTemporaryDirectory, makeAbsolute, removePathForcibly)
import System.FilePath ((</>))
import System.IO (stderr)
import System.Posix.Process (getProcessID)

import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as T

import Console.LarpTools.Exit (exitWithCode, failCommandOnce, usageError)
import Console.LarpTools.Setup (optionalConfig)
import LarpTools.Cli.Types (Common, MutateOptions (..))
import LarpTools.Config (Config (..), CpuConfig (..))
import LarpTools.Cpu (runMachineIO)
import LarpTools.Cpu.CoreChoice (CoreChoice (..))
import LarpTools.Mutate (MutateInput (..), describeMutateError, mutate, mutateErrorExitCode)
import LarpTools.Mutate.Plan (parsePlan, planFolder)
import LarpTools.Mutate.Render (mutateOutcomeJson, renderMutateOutcome)
import LarpTools.Mutate.Verdict (outcomeExitCode)
import LarpTools.Mutate.Work (runWorkIO)
import LarpTools.Pool (runPoolIO)


-- | Run @mutate@.
run :: Common -> MutateOptions -> IO ()
run common options = do
    config <- optionalConfig common
    let cpuTable = config >>= (.cpu)
    planPath <- makeAbsolute options.planFile
    planText <-
        try (BS.readFile planPath) >>= \case
            Left (e :: IOException) -> usageError $ "mutate: cannot read the plan " <> T.pack planPath <> ": " <> T.pack (show e)
            Right bytes -> either (const $ usageError $ "mutate: the plan " <> T.pack planPath <> " is not UTF-8 text") pure $ TE.decodeUtf8' bytes
    plan <- case parsePlan planText of
        Left problems -> usageError $ T.intercalate "\n" $ ("mutate: the plan " <> T.pack planPath <> " is refused:") : map ("  " <>) problems
        Right p -> pure p
    folder <- canonicalizePath $ planFolder planPath plan
    work <- newWorkFolder
    let input =
            MutateInput
                { plan
                , folder
                , cores = fromMaybe AutoCores $ options.cores <|> ((.defaultCores) <$> cpuTable)
                , jobs = options.jobs
                , timeout = options.timeout
                , keep = options.keep
                , work
                }
    result <-
        (runEff . runMachineIO (cpuTable >>= (.gameRunning)) . runWorkIO work (T.hPutStrLn stderr) . runPoolIO $ mutate input)
            `finally` unless options.keep (removePathForcibly work)
    case result of
        Left failure -> failCommandOnce "mutate" (describeMutateError failure) (mutateErrorExitCode failure)
        Right outcome -> do
            if options.json
                then LBC.putStrLn $ encodePretty $ mutateOutcomeJson outcome
                else T.putStr $ renderMutateOutcome outcome
            exitWithCode $ outcomeExitCode outcome


-- | A new folder of the run's own under the temporary folder
-- (@$TMPDIR@).
newWorkFolder :: IO FilePath
newWorkFolder = do
    tmp <- getTemporaryDirectory
    pid <- getProcessID
    now <- getCurrentTime
    let folder = tmp </> ("larp-tools-mutate-" <> show pid <> "-" <> show (floor (utctDayTime now) :: Integer))
    createDirectory folder
    pure folder
