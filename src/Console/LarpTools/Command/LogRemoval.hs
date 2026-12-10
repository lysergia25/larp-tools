{- | @larp-tools log removal@: the device removals in a play log. It reads
the log and nothing else (no config, no forge).
-}
module Console.LarpTools.Command.LogRemoval
    ( run
    ) where

import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Foldable (toList)
import Effectful (runEff)

import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommandOnce)
import LarpTools.Cli.Types (LogRemovalOptions (..))
import LarpTools.Files (runFilesIO)
import LarpTools.PlayLog (RemovalInput (..), describeLogRemovalError, findRemovals, removalExitCode, removalsJson)
import LarpTools.PlayLog.Render (renderRemovals)


-- | Run @log removal@.
run :: LogRemovalOptions -> IO ()
run options = do
    result <- runEff . runFilesIO $ findRemovals RemovalInput {playLog = options.playLog, before = fromIntegral options.beforeSeconds}
    case result of
        Left failure -> failCommandOnce "log removal" (describeLogRemovalError failure) (removalExitCode failure)
        Right removals
            | options.json -> LBC.putStrLn $ encodePretty $ removalsJson options.playLog removals
            | otherwise -> T.putStr $ renderRemovals $ toList removals
