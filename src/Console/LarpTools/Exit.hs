{- | How a run ends: errors on stderr, each line prefixed with
@larp-tools:@ (and the command's words), and the exit code.
-}
module Console.LarpTools.Exit
    ( usageError
    , failCommand
    , failCommandOnce
    , exitWithCode
    ) where

import Data.Text (Text)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

import Data.Text qualified as T
import Data.Text.IO qualified as T


-- | A usage or config error: the message, exit 2.
usageError :: Text -> IO a
usageError message = do
    T.hPutStrLn stderr $ "larp-tools: " <> message
    exitWith $ ExitFailure 2


-- | A command's error: each of its lines prefixed with the command's
-- words, and its exit code.
failCommand :: Text -> Text -> Int -> IO a
failCommand name message code = do
    T.hPutStr stderr $ T.unlines $ map (("larp-tools: " <> name <> ": ") <>) $ T.lines message
    exitWith $ ExitFailure code


-- | A command's error, the prefix before its first line only.
failCommandOnce :: Text -> Text -> Int -> IO a
failCommandOnce name message code = do
    T.hPutStrLn stderr $ "larp-tools: " <> name <> ": " <> message
    exitWith $ ExitFailure code


-- | Exit with the code a report decided; 0 returns.
exitWithCode :: Int -> IO ()
exitWithCode = \case
    0 -> pure ()
    code -> exitWith $ ExitFailure code
