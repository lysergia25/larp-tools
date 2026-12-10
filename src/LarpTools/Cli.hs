{-# LANGUAGE DeriveDataTypeable #-}

{- | The command line, parsed purely with cmdargs' Annotate interface into
an 'Invocation'. cmdargs needs a record-per-mode type ('Args'); it stays
in this module, and the rest of the tool sees only 'Invocation'.
-}
module LarpTools.Cli
    ( Invocation (..)
    , Command (..)
    , DoctorScope (..)
    , WatchOptions (..)
    , ReviewPostOptions (..)
    , Parsed (..)
    , parseArgs
    , parseTime
    ) where

import Control.Applicative ((<|>))
import Data.Data (Data)
import Data.Maybe (isJust)
import Data.Time (UTCTime, zonedTimeToUTC)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Data.Version (showVersion)
import Numeric.Natural (Natural)
import System.Console.CmdArgs.Annotate (Annotate ((:=)), record, (+=))
import System.Console.CmdArgs.Explicit
    ( HelpFormat (HelpFormatDefault)
    , Mode (..)
    , flagHelpSimple
    , flagVersion
    , helpText
    , process
    , toGroup
    )
import System.Console.CmdArgs.Implicit (Ann, CmdArgs (..), cmdArgsMode_)
import Text.Read (readMaybe)

import Data.Text qualified as T
import System.Console.CmdArgs.Implicit qualified as CmdArgs

import Data.Text (Text)

import LarpTools.Forge.Review (ReviewEvent (..))
import LarpTools.Forge.Types (ForgeNumber (..), HostId (..), ShaPrefix, mkShaPrefix)
import LarpTools.Log (Verbosity (..))
import Paths_larp_tools (version)


-- | What to run, and the options every command shares.
data Invocation = Invocation
    { configFile :: Maybe FilePath
    -- ^ Instead of the default config path.
    , selectedHost :: Maybe HostId
    -- ^ Instead of the config's default host.
    , verbosity :: Verbosity
    , command :: Command
    }
    deriving stock (Eq, Show)


-- | The commands.
data Command
    = -- | Check config, token, git and the API, and report a challenge.
      Doctor DoctorScope
    | -- | Report what is new on the pull requests we follow.
      Watch WatchOptions
    | -- | Post a review, checked before and read back after.
      ReviewPost ReviewPostOptions
    deriving stock (Eq, Show)


-- | Which hosts @doctor@ checks.
data DoctorScope
    = -- | The one the run uses: @--host@, or the default.
      SelectedHost
    | -- | Every configured host.
      AllHosts
    deriving stock (Eq, Show)


-- | @watch@'s options.
data WatchOptions = WatchOptions
    { waitSeconds :: Maybe Natural
    -- ^ Check every so many seconds until there is news.
    , watchlistFile :: Maybe FilePath
    -- ^ Others' threads to follow (see 'LarpTools.Watch.parseWatchlist').
    , sinceTime :: Maybe UTCTime
    -- ^ Look back to this time instead of the last check's start.
    , extra :: [ForgeNumber]
    -- ^ More threads to follow, this run only.
    }
    deriving stock (Eq, Show)


-- | @review post@'s options: post-review.sh's arguments, in its order.
data ReviewPostOptions = ReviewPostOptions
    { number :: ForgeNumber
    , event :: ReviewEvent
    , expectedHead :: ShaPrefix
    , bodyFile :: FilePath
    , commentsFile :: Maybe FilePath
    , seenAfter :: Maybe UTCTime
    , dryRun :: Bool
    , allow :: Maybe Text
    -- ^ A configured privacy term to let through, spelled as configured.
    }
    deriving stock (Eq, Show)


-- | The outcome of parsing: run, or print help or the version and stop.
data Parsed
    = Run Invocation
    | ShowText String
    deriving stock (Eq, Show)


-- | Parse the arguments; 'Left' carries cmdargs' message for a usage error.
parseArgs :: [String] -> Either String Parsed
parseArgs argv = process argsMode argv >>= toParsed
  where
    toParsed parsed = case (cmdArgsHelp parsed, cmdArgsVersion parsed) of
        (Just help, _) -> Right $ ShowText help
        (_, Just v) -> Right $ ShowText v
        _ -> Run <$> toInvocation (cmdArgsValue parsed)


-- | cmdargs' view: one record per command.
data Args
    = DoctorArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , all_hosts :: Bool
        }
    | WatchArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , wait :: Maybe Int
        , watchlist :: Maybe FilePath
        , since :: Maybe String
        , numbers :: [String]
        }
    | ReviewPostArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , seen_after :: Maybe String
        , dry_run :: Bool
        , allow_term :: Maybe String
        , positional :: [String]
        }
    deriving stock (Data, Show)


-- | The checks cmdargs cannot express: options that exclude each other.
toInvocation :: Args -> Either String Invocation
toInvocation = \case
    DoctorArgs {config, host, verbose, all_hosts}
        | all_hosts && isJust host -> Left "doctor: give --host or --all-hosts, not both"
        | otherwise ->
            Right $
                common config host verbose $
                    Doctor $
                        if all_hosts then AllHosts else SelectedHost
    WatchArgs {config, host, verbose, wait, watchlist, since, numbers} -> do
        waitSeconds <- traverse positive wait
        sinceTime <- traverse (\t -> maybe (Left $ "watch: --since: not a time: " <> t) Right $ parseTime t) since
        extra <- traverse threadNumber numbers
        pure $ common config host verbose $ Watch WatchOptions {waitSeconds, watchlistFile = watchlist, sinceTime, extra}
    ReviewPostArgs {config, host, verbose, seen_after, dry_run, allow_term, positional} -> do
        (prText, eventText, headText, bodyFile, commentsFile) <- case positional of
            [a, b, c, d] -> Right (a, b, c, d, Nothing)
            [a, b, c, d, e] -> Right (a, b, c, d, Just e)
            _ -> Left reviewUsage
        number <- maybe (Left $ "review post: not a pull request number: " <> prText) (Right . ForgeNumber) $ readMaybe prText
        event <- case eventText of
            "APPROVE" -> Right Approve
            "REQUEST_CHANGES" -> Right RequestChanges
            "COMMENT" -> Right Comment
            other -> Left $ "review post: the event is APPROVE, REQUEST_CHANGES or COMMENT, not " <> other
        expectedHead <- either (Left . ("review post: " <>) . T.unpack) Right $ mkShaPrefix $ T.pack headText
        seenAfter <- traverse (\t -> maybe (Left $ "review post: --seen-after: not a time: " <> t) Right $ parseTime t) seen_after
        pure $
            common config host verbose $
                ReviewPost
                    ReviewPostOptions
                        { number
                        , event
                        , expectedHead
                        , bodyFile
                        , commentsFile
                        , seenAfter
                        , dryRun = dry_run
                        , allow = T.pack <$> allow_term
                        }
  where
    reviewUsage =
        "usage: larp-tools review post [--seen-after TIME] [--dry-run] [--allow TERM]"
            <> " PR APPROVE|REQUEST_CHANGES|COMMENT HEAD-PREFIX BODY-FILE [COMMENTS-FILE]"
    positive n
        | n > 0 = Right $ fromIntegral n
        | otherwise = Left $ "watch: --wait: give a number of seconds above 0, not " <> show n
    threadNumber raw = maybe (Left $ "watch: not a thread number: " <> raw) (Right . ForgeNumber) $ readMaybe raw


-- | An ISO 8601 time with a zone (@2026-12-08T10:05:00Z@ or
-- @2026-12-08T11:05:00+01:00@), as UTC.
parseTime :: String -> Maybe UTCTime
parseTime raw = iso8601ParseM raw <|> (zonedTimeToUTC <$> iso8601ParseM raw)


-- | The options every command shares, around its command.
common :: Maybe FilePath -> Maybe String -> Bool -> Command -> Invocation
common config host verbose command =
    Invocation
        { configFile = config
        , selectedHost = HostId . T.pack <$> host
        , verbosity = if verbose then Verbose else Quiet
        , command
        }


-- | @larp-tools COMMAND ...@. cmdargs treats a one-element 'modes_' as a
-- program without commands, so the commands, each built from its
-- annotation, sit under an explicit parent mode that has only help and
-- version flags and refuses to run without a command.
argsMode :: Mode (CmdArgs Args)
argsMode = parent
  where
    parent =
        doctorMode
            { modeNames = ["larp-tools"]
            , modeHelp = "A Forgejo client for working on larp."
            , modeHelpSuffix = []
            , modeGroupModes = toGroup [doctorMode, watchMode, reviewMode]
            , modeGroupFlags =
                toGroup
                    [ flagHelpSimple $ \v -> v {cmdArgsHelp = Just $ show $ helpText [] HelpFormatDefault parent}
                    , flagVersion $ \v -> v {cmdArgsVersion = Just $ "larp-tools " <> showVersion version <> "\n"}
                    ]
            , modeArgs = ([], Nothing)
            , modeCheck = \v ->
                if isJust (cmdArgsHelp v) || isJust (cmdArgsVersion v)
                    then Right v
                    else Left "give a command (doctor, watch, review post); --help lists them"
            }
    -- @review@ is a group: its one command so far is @post@.
    reviewMode =
        postMode
            { modeNames = ["review"]
            , modeHelp = "Reviews: post"
            , modeGroupModes = toGroup [postMode]
            , modeGroupFlags = toGroup []
            , modeArgs = ([], Nothing)
            , modeCheck = const $ Left "give a review command (post)"
            }
    postMode = (commandMode reviewPostAnnotation) {modeNames = ["post"]}
    doctorMode = (commandMode doctorAnnotation) {modeNames = ["doctor"]}
    watchMode = (commandMode watchAnnotation) {modeNames = ["watch"]}


-- | A command's mode, from its annotation.
commandMode :: Annotate Ann -> Mode (CmdArgs Args)
commandMode = cmdArgsMode_


doctorAnnotation :: Annotate Ann
doctorAnnotation =
    record
        DoctorArgs {config = Nothing, host = Nothing, verbose = False, all_hosts = False}
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , all_hosts := False += CmdArgs.help "Check every configured host, not only one"
        ]
        += CmdArgs.help "Check the config, the token, git and the API; report a Cloudflare challenge"
        += CmdArgs.program "larp-tools doctor"
        += CmdArgs.summary ("larp-tools " <> showVersion version)


watchAnnotation :: Annotate Ann
watchAnnotation =
    record
        WatchArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , wait = Nothing
            , watchlist = Nothing
            , since = Nothing
            , numbers = []
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , wait := Nothing
            += CmdArgs.help "Check every SECS seconds until there is news, then print it and exit"
            += CmdArgs.typ "SECS"
        , watchlist := Nothing
            += CmdArgs.help "Others' threads to follow: a number first on each line, then a note"
            += CmdArgs.typFile
        , since := Nothing
            += CmdArgs.help "Look back to this ISO 8601 time instead of the last check"
            += CmdArgs.typ "TIME"
        , numbers := [] += CmdArgs.args += CmdArgs.typ "N"
        ]
        += CmdArgs.help
            "Print what is new on our pull requests, the watchlist's threads and N...: comments, reviews, pushes, state changes, a head past our review, conflicts"
        += CmdArgs.program "larp-tools watch"


reviewPostAnnotation :: Annotate Ann
reviewPostAnnotation =
    record
        ReviewPostArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , seen_after = Nothing
            , dry_run = False
            , allow_term = Nothing
            , positional = []
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , seen_after := Nothing
            += CmdArgs.help "Others' comments and reviews up to this ISO 8601 time have been read"
            += CmdArgs.typ "TIME"
        , dry_run := False += CmdArgs.help "Run every check, then print what would be sent instead of sending"
        , allow_term := Nothing
            += CmdArgs.name "allow"
            += CmdArgs.explicit
            += CmdArgs.help "Let one configured privacy term through, spelled as in the config"
            += CmdArgs.typ "TERM"
        , positional := [] += CmdArgs.args += CmdArgs.typ "PR EVENT HEAD BODY [COMMENTS]"
        ]
        += CmdArgs.help
            "Post a review on upstream: check the pull request, the comments' lines, newer activity and privacy, post it pending, read it back, submit, read back. EVENT is APPROVE, REQUEST_CHANGES or COMMENT; HEAD is the head's first 7+ hex digits; COMMENTS is a JSON array of {path, line, side, body[, start_line]}. Exits: 2 usage, 3 closed, locked or moved, 4 privacy, 5 read-back, 6 not in the diff, 7 newer activity"
        += CmdArgs.program "larp-tools review post"


-- | The shared options' help.
configHelp, hostHelp, verboseHelp :: Ann
configHelp = CmdArgs.help "Config file (default: $XDG_CONFIG_HOME/larp-tools/config.toml)"
hostHelp = CmdArgs.help "The configured host to use (default: the config's default-host)"
verboseHelp = CmdArgs.help "Log each request to stderr"
