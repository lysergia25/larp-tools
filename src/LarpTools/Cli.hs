{-# LANGUAGE DeriveDataTypeable #-}

{- | The command line, parsed purely with cmdargs' Annotate interface into
an 'Invocation'. cmdargs needs a record-per-mode type ('Args'); it stays
in this module, and the rest of the tool sees only 'Invocation'.
-}
module LarpTools.Cli
    ( Invocation (..)
    , Command (..)
    , DoctorScope (..)
    , Parsed (..)
    , parseArgs
    ) where

import Data.Data (Data)
import Data.Maybe (isJust)
import Data.Version (showVersion)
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

import Data.Text qualified as T
import System.Console.CmdArgs.Implicit qualified as CmdArgs

import LarpTools.Forge.Types (HostId (..))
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
newtype Command
    = -- | Check config, token, git and the API, and report a challenge.
      Doctor DoctorScope
    deriving stock (Eq, Show)


-- | Which hosts @doctor@ checks.
data DoctorScope
    = -- | The one the run uses: @--host@, or the default.
      SelectedHost
    | -- | Every configured host.
      AllHosts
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
data Args = DoctorArgs
    { config :: Maybe FilePath
    , host :: Maybe String
    , verbose :: Bool
    , all_hosts :: Bool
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
            , modeGroupModes = toGroup [doctorMode]
            , modeGroupFlags =
                toGroup
                    [ flagHelpSimple $ \v -> v {cmdArgsHelp = Just $ show $ helpText [] HelpFormatDefault parent}
                    , flagVersion $ \v -> v {cmdArgsVersion = Just $ "larp-tools " <> showVersion version <> "\n"}
                    ]
            , modeArgs = ([], Nothing)
            , modeCheck = \v ->
                if isJust (cmdArgsHelp v) || isJust (cmdArgsVersion v)
                    then Right v
                    else Left "give a command (doctor); --help lists them"
            }
    doctorMode = (commandMode doctorAnnotation) {modeNames = ["doctor"]}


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


-- | The shared options' help.
configHelp, hostHelp, verboseHelp :: Ann
configHelp = CmdArgs.help "Config file (default: $XDG_CONFIG_HOME/larp-tools/config.toml)"
hostHelp = CmdArgs.help "The configured host to use (default: the config's default-host)"
verboseHelp = CmdArgs.help "Log each request to stderr"
