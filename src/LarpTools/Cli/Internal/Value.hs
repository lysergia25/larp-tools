{- | The values the command line's flags and arguments take, each parsed
into its type as cmdargs reads it, and the flags several commands share.
Only "LarpTools.Cli" and its modules use them.
-}
module LarpTools.Cli.Internal.Value
    ( -- * Values
      Parse
    , positiveNumber
    , forgeNumber
    , seconds
    , time
    , parseTime
    , nonEmptyText
    , filePath
    , branch
    , sha
    , shaPrefix
    , repoRef
    , reviewEvent
    , publishStep
    , testerName
    , stamp
    , programHash
    , settingsSpec
    , coreChoice
    , assetKind
    , wake
    , colourChoice

      -- * Flags and arguments
    , valued
    , positional
    , need
    , seenAfterFlag
    , dryRunFlag
    ) where

import Control.Applicative ((<|>))
import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.Char (isDigit)
import Data.Text (Text)
import Data.Time (UTCTime, zonedTimeToUTC)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Numeric.Natural (Natural)
import System.Console.CmdArgs.Explicit (Arg, Flag, FlagHelp, Help, Name, flagArg, flagBool, flagReq)
import Text.Read (readMaybe)

import Data.Text qualified as T

import LarpTools.Colour.Choice (ColourChoice, parseColourChoice)
import LarpTools.Cpu.CoreChoice (CoreChoice, parseCoreChoice)
import LarpTools.Forge.Review (ReviewEvent, parseReviewEvent)
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , RepoRef
    , Sha
    , ShaPrefix
    , mkSha
    , mkShaPrefix
    , parseRepoRef
    )
import LarpTools.Publish.PlayList (Stamp, mkStamp)
import LarpTools.Publish.Step (Step, parseStep)
import LarpTools.Publish.Tester (TesterName, parseTesterName)
import LarpTools.Release.AssetKind (AssetKind, parseAssetKind)
import LarpTools.Shader.ProgramHash (ProgramHash, mkProgramHash)
import LarpTools.Shader.Settings (SettingsSpec, parseSettingsSpec)
import LarpTools.Watch.Wake (Wake, parseWake)


-- | A value's parser; 'Left' says what was wanted.
type Parse a = String -> Either String a


-- | A whole number above 0, digits only.
positiveNumber :: Parse Natural
positiveNumber raw = maybe (Left "a number above 0") Right $ do
    guard $ not (null raw) && all isDigit raw
    n <- readMaybe raw
    n <$ guard (n > 0)


forgeNumber :: Parse ForgeNumber
forgeNumber = fmap ForgeNumber . positiveNumber


seconds :: Parse Natural
seconds raw = first (const $ "give a number of seconds above 0, not " <> raw) $ positiveNumber raw


time :: Parse UTCTime
time raw = maybe (Left $ "not a time: " <> raw) Right $ parseTime raw


nonEmptyText :: Parse Text
nonEmptyText = \case
    "" -> Left "give a value, not an empty one"
    raw -> Right $ T.pack raw


filePath :: Parse FilePath
filePath = fmap T.unpack . nonEmptyText


branch :: Parse BranchName
branch = fmap BranchName . nonEmptyText


sha :: Parse Sha
sha = first T.unpack . mkSha . T.pack


shaPrefix :: Parse ShaPrefix
shaPrefix = first T.unpack . mkShaPrefix . T.pack


repoRef :: Parse RepoRef
repoRef = first T.unpack . parseRepoRef . T.pack


reviewEvent :: Parse ReviewEvent
reviewEvent = first T.unpack . parseReviewEvent . T.pack


publishStep :: Parse Step
publishStep = first T.unpack . parseStep . T.pack


testerName :: Parse TesterName
testerName = first T.unpack . parseTesterName . T.pack


stamp :: Parse Stamp
stamp = first T.unpack . mkStamp . T.pack


programHash :: Parse ProgramHash
programHash = first T.unpack . mkProgramHash . T.pack


settingsSpec :: Parse SettingsSpec
settingsSpec = first T.unpack . parseSettingsSpec . T.pack


coreChoice :: Parse CoreChoice
coreChoice = first T.unpack . parseCoreChoice . T.pack


assetKind :: Parse AssetKind
assetKind = first T.unpack . parseAssetKind . T.pack


wake :: Parse Wake
wake = first T.unpack . parseWake . T.pack


-- | @auto@, @always@ or @never@ (@--color@).
colourChoice :: Parse ColourChoice
colourChoice = first T.unpack . parseColourChoice . T.pack


-- | A flag taking a value (names: the long one first), parsed into its
-- type as it is read; an error names the flag.
valued :: [Name] -> FlagHelp -> Help -> Parse v -> (v -> a -> a) -> Flag a
valued names typ help parse set = flagReq names update typ help
  where
    update raw a = first (("--" <> concat (take 1 names) <> ": ") <>) $ (`set` a) <$> parse raw


-- | A positional argument, parsed into its type as it is read. cmdargs
-- words the error as @Unhandled argument, TYP must be WANTED: VALUE@.
-- Every positional argument is optional to cmdargs, so that @--help@ works
-- without them; the command's 'finish' requires them.
positional :: FlagHelp -> String -> Parse v -> (v -> a -> a) -> Arg a
positional typ wanted parse set = flagArg update typ
  where
    update raw a = case parse raw of
        Right v -> Right $ set v a
        Left _ -> Left $ filter (`notElem` ("[]" :: String)) typ <> " must be " <> wanted


-- | A required value, or the message for its absence.
need :: String -> Maybe a -> Either String a
need missing = maybe (Left missing) Right


-- | An ISO 8601 time with a zone (@2026-12-08T10:05:00Z@ or
-- @2026-12-08T11:05:00+01:00@), as UTC.
parseTime :: String -> Maybe UTCTime
parseTime raw = iso8601ParseM raw <|> (zonedTimeToUTC <$> iso8601ParseM raw)


-- | @--seen-after@, for @review post@ and @comment@.
seenAfterFlag :: (UTCTime -> a -> a) -> Flag a
seenAfterFlag = valued ["seen-after", "s"] "TIME" "Others' comments and reviews up to this ISO 8601 time have been read" time


-- | @--dry-run@, with the short names given.
dryRunFlag :: [Name] -> (Bool -> a -> a) -> Flag a
dryRunFlag shorts set = flagBool ("dry-run" : shorts) set "Run every check, then print what would be sent instead of sending"
