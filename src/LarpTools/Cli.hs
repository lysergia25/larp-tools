{- | The command line, parsed purely with cmdargs' Explicit interface into
an 'Invocation'. Each command is defined once, beside its mode: its flags
and arguments parse into their types as they are read, and its required
values are checked in one place when the line ends, giving the typed
'Command'.
-}
module LarpTools.Cli
    ( parseArgs
    , parseTime
    , programMode
    ) where

import System.Console.CmdArgs.Explicit (Mode)

import LarpTools.Cli.Check (doctor, watch)
import LarpTools.Cli.Internal.Node (Node (..), group)
import LarpTools.Cli.Internal.Value (parseTime)
import LarpTools.Cli.Local (logGroup, mutateCommand, shaderGroup)
import LarpTools.Cli.Releases (fetchBase, packageGroup, publish, releaseGroup)
import LarpTools.Cli.Threads (comment, pullGroup, reviewGroup)
import LarpTools.Cli.Types (Parsed)


-- | Parse the arguments; 'Left' carries the message for a usage error,
-- which names the command and the flag or argument at fault.
parseArgs :: [String] -> Either String Parsed
parseArgs = program.parse []


-- | Every command's mode as help lists them, groups included: its
-- word, help and flags, for checks over the whole command line.
programMode :: Mode ()
programMode = program.shape


-- | @larp-tools COMMAND ...@: every command, in the order help lists them.
program :: Node
program =
    group
        "larp-tools"
        "A Forgejo client for working on larp."
        "give a command (doctor, watch, review, pr, comment, fetch-base, release, publish, package, log, shader, mutate); --help lists them"
        [ doctor
        , watch
        , reviewGroup
        , pullGroup
        , comment
        , fetchBase
        , releaseGroup
        , publish
        , packageGroup
        , logGroup
        , shaderGroup
        , mutateCommand
        ]
