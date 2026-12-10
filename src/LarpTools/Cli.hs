{-# LANGUAGE DeriveDataTypeable #-}

{- | The command line, parsed purely with cmdargs' Annotate interface into
an 'Invocation'. cmdargs needs a record-per-mode type ('Args'); it stays
in this module, and the rest of the tool sees only 'Invocation'.
-}
module LarpTools.Cli
    ( Invocation (..)
    , Command (..)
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

import System.Console.CmdArgs.Implicit qualified as CmdArgs

import LarpTools.Log (Verbosity (..))
import Paths_larp_tools (version)


-- | What to run, and the options every command shares.
data Invocation = Invocation
    { configFile :: Maybe FilePath
    -- ^ Instead of the default config path.
    , verbosity :: Verbosity
    , command :: Command
    }
    deriving stock (Eq, Show)


-- | The commands.
data Command
    = -- | Check config, token, git and the API, and report a challenge.
      Doctor
    deriving stock (Eq, Show)


-- | The outcome of parsing: run, or print help or the version and stop.
data Parsed
    = Run Invocation
    | ShowText String
    deriving stock (Eq, Show)


-- | Parse the arguments; 'Left' carries cmdargs' message for a usage error.
parseArgs :: [String] -> Either String Parsed
parseArgs argv = toParsed <$> process argsMode argv
  where
    toParsed parsed = case (cmdArgsHelp parsed, cmdArgsVersion parsed) of
        (Just help, _) -> ShowText help
        (_, Just v) -> ShowText v
        _ -> Run $ toInvocation $ cmdArgsValue parsed


-- | cmdargs' view: one record per command.
data Args = DoctorArgs
    { config :: Maybe FilePath
    , verbose :: Bool
    }
    deriving stock (Data, Show)


toInvocation :: Args -> Invocation
toInvocation = \case
    DoctorArgs {config, verbose} ->
        Invocation
            { configFile = config
            , verbosity = if verbose then Verbose else Quiet
            , command = Doctor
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
        DoctorArgs {config = Nothing, verbose = False}
        [ config := Nothing
            += CmdArgs.help "Config file (default: $XDG_CONFIG_HOME/larp-tools/config.toml)"
            += CmdArgs.typFile
        , verbose := False += CmdArgs.help "Log each request to stderr"
        ]
        += CmdArgs.help "Check the config, the token, git and the API; report a Cloudflare challenge"
        += CmdArgs.program "larp-tools doctor"
        += CmdArgs.summary ("larp-tools " <> showVersion version)
