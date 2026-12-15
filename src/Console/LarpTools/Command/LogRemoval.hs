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

import Console.LarpTools.Exit (failCommand)
import Console.LarpTools.Print (putStyled)
import LarpTools.Cli.Types (Common, LogRemovalOptions (..))
import LarpTools.Files (runFilesIO)
import LarpTools.PlayLog (RemovalInput (..), describeLogRemovalError, findRemovals, removalExitCode, removalsJson)
import LarpTools.PlayLog.Render (renderRemovals)


-- | Run @log removal@.
run :: Common -> LogRemovalOptions -> IO ()
run common options = do
    result <- runEff . runFilesIO $ findRemovals RemovalInput {playLog = options.playLog, before = fromIntegral options.beforeSeconds}
    case result of
        Left failure -> failCommand "log removal" (describeLogRemovalError failure) (removalExitCode failure)
        Right removals
            | options.json -> LBC.putStrLn $ encodePretty $ removalsJson options.playLog removals
            | otherwise -> putStyled common $ renderRemovals $ toList removals
