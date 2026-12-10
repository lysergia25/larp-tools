{- | @log removal@: the device removals in a play log, each read into a
typed 'Removal'. The one effect is reading the file, line by line
('foldLines'); the scan ('LarpTools.PlayLog.Scan') and the analysis
('LarpTools.PlayLog.Removal') are pure.
-}
module LarpTools.PlayLog
    ( RemovalInput (..)
    , LogRemovalError (..)
    , findRemovals
    , describeLogRemovalError
    , removalExitCode
    , removalsJson
    ) where

import Data.Aeson (Value, object, (.=))
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Effectful (Eff, (:>))

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import LarpTools.Files (FileFailure, Files, describeFileFailure, foldLines)
import LarpTools.PlayLog.Removal (Removal, analyse)
import LarpTools.PlayLog.Scan (finishScan, scanLine, startScan)


-- | What @log removal@ reads.
data RemovalInput = RemovalInput
    { playLog :: FilePath
    , before :: NominalDiffTime
    -- ^ How far before the stop the card times reach.
    }
    deriving stock (Eq, Show)


-- | Why there is no report.
data LogRemovalError
    = LogUnreadable FileFailure
    | NoRemoval FilePath
    deriving stock (Eq, Show)


-- | Every device removal in the log, in order.
findRemovals :: (Files :> es) => RemovalInput -> Eff es (Either LogRemovalError (NonEmpty Removal))
findRemovals input = do
    scanned <- foldLines input.playLog scanLine (startScan input.before)
    pure $ case scanned of
        Left failure -> Left $ LogUnreadable failure
        Right scan ->
            maybe (Left $ NoRemoval input.playLog) Right $
                NE.nonEmpty $
                    mapMaybe (analyse input.before) $
                        finishScan scan


-- | One line for a person.
describeLogRemovalError :: LogRemovalError -> Text
describeLogRemovalError = \case
    LogUnreadable failure -> describeFileFailure failure
    NoRemoval path -> T.pack path <> ": no device removal found"


-- | 1 the log could not be read, 3 it has no removal.
removalExitCode :: LogRemovalError -> Int
removalExitCode = \case
    LogUnreadable _ -> 1
    NoRemoval _ -> 3


-- | @{"play_log": PATH, "removals": [...]}@.
removalsJson :: FilePath -> NonEmpty Removal -> Value
removalsJson path removals = object ["play_log" .= path, "removals" .= removals]
