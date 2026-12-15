{- | The command line's machinery over cmdargs' Explicit interface: a
'Node' is a command ('leaf', from its 'Spec') or a group of them
('group'); every command takes the shared flags, @--help@ and
@--version@. Only "LarpTools.Cli" and its modules use it.
-}
module LarpTools.Cli.Internal.Node
    ( Node (..)
    , Spec (..)
    , leaf
    , group
    , onPart
    ) where

import Data.Bifunctor (first)
import Data.List (isPrefixOf)
import Data.Version (showVersion)
import System.Console.CmdArgs.Explicit
    ( Arg (..)
    , Flag (..)
    , Group (..)
    , Help
    , HelpFormat (..)
    , Mode (..)
    , Name
    , Update
    , flagBool
    , flagHelpFormat
    , flagNumericVersion
    , flagVersion
    , helpText
    , modeEmpty
    , process
    , remap2
    , toGroup
    )
import System.Console.CmdArgs.Text (showText)

import LarpTools.Cli.Internal.Value (colourChoice, filePath, nonEmptyText, valued)
import LarpTools.Cli.Types (Command, Common (..), Invocation (..), Parsed (..))
import LarpTools.Colour.Choice (ColourChoice (..))
import LarpTools.Forge.Types (HostId (..))
import LarpTools.Log (Verbosity (..))
import Paths_larp_tools (version)


-- | A command or a group of commands. 'shape' is its mode for listings
-- and help (named by its own word); 'parse' reads the arguments after its
-- word, given the words before it.
data Node = Node
    { shape :: Mode ()
    , parse :: [String] -> [String] -> Either String Parsed
    }


-- | One command, defined once: its word and help, the value its flags
-- and arguments build, and how that value becomes the command.
data Spec b = Spec
    { name :: Name
    , help :: Help
    , start :: b
    -- ^ Before any flag or argument.
    , flags :: [Flag b]
    -- ^ Its own flags, after the shared ones in help.
    , args :: ([Arg b], Maybe (Arg b))
    -- ^ Its positional arguments in order, and what takes the rest.
    , finish :: Common -> b -> Either String Command
    -- ^ At the line's end: the required values, and the rules across
    -- flags, checked in one place.
    }


-- | A command's line so far: the shared options, its own value, and the
-- text to print instead of running (help, the version).
data Draft b = Draft
    { shared :: Common
    , own :: b
    , shown :: Maybe String
    }


-- | A group's line: a command picked, text to print, or neither.
data Pick
    = Picked Node
    | Shown String
    | NoCommand


-- | A command's node. Every error is prefixed with the command's words;
-- @--help@ wins over a missing value because nothing is required until
-- 'finish'.
leaf :: Spec b -> Node
leaf spec = Node {shape = remap2 (const ()) (const startDraft) $ commandMode [spec.name], parse}
  where
    startDraft = Draft {shared = Common Nothing Nothing Quiet ColourAuto, own = spec.start, shown = Nothing}
    parse before argv = first ((unwords (drop 1 before <> [spec.name]) <> ": ") <>) $ do
        line <- process (commandMode $ before <> [spec.name]) argv
        case line.shown of
            Just text -> Right $ ShowText text
            Nothing -> Run . invocation line.shared <$> spec.finish line.shared line.own
    invocation common command' = Invocation {common, command = command'}
    commandMode words' = self
      where
        self =
            (modeEmpty startDraft)
                { modeNames = [unwords words']
                , modeHelp = spec.help
                , modeArgs = (map ownArg $ fst spec.args, ownArg <$> snd spec.args)
                , modeGroupFlags =
                    Group
                        { groupUnnamed = []
                        , groupHidden = []
                        , groupNamed =
                            [
                                ( "Common flags"
                                , map (onPart (.shared) (\v d -> d {shared = v})) sharedFlags
                                    <> map (onPart (.own) (\v d -> d {own = v})) spec.flags
                                    <> textFlags (\v d -> d {shown = Just v}) ["larp-tools " <> showVersion version] self id
                                )
                            ]
                        }
                }
    ownArg a = a {argValue = onUpdate (.own) (\v d -> d {own = v}) a.argValue}


-- | A group: its word, help, the message when no command follows, and
-- its commands. The first argument picks a command when it is not a flag
-- (cmdargs' own lookup: a unique prefix will do); otherwise the group's
-- own flags are read.
group :: Name -> Help -> String -> [Node] -> Node
group name help refusal children = Node {shape = remap2 (const ()) (const NoCommand) $ groupMode [name], parse}
  where
    parse before argv =
        first (prefix <>) (process (groupMode words') picking) >>= \case
            Picked child -> child.parse words' rest
            Shown text -> Right $ ShowText text
            NoCommand -> Left refusal
      where
        words' = before <> [name]
        prefix = concatMap (<> ": ") $ take 1 $ filter (not . null) [unwords $ drop 1 words']
        (picking, rest) = case argv of
            word : more | not ("-" `isPrefixOf` word) -> ([word], more)
            _ -> (argv, [])
    groupMode words' = self
      where
        self =
            (modeEmpty NoCommand)
                { modeNames = [unwords words']
                , modeHelp = help
                , modeGroupModes = toGroup [remap2 (const $ Picked child) (const ()) child.shape | child <- children]
                , modeGroupFlags = toGroup $ textFlags (const . Shown) [] self oneMode
                }
    oneMode = \case
        HelpFormatDefault -> HelpFormatOne
        other -> other


-- | @--help@ (with cmdargs' formats), @--version@ and @--numeric-version@,
-- each setting the text to print; help has the header lines given.
textFlags :: (String -> a -> a) -> [String] -> Mode a -> (HelpFormat -> HelpFormat) -> [Flag a]
textFlags set header self format =
    [ flagHelpFormat $ \helpFormat textFormat -> set $ showText textFormat $ helpText header (format helpFormat) self
    , flagVersion $ set $ "larp-tools " <> showVersion version <> "\n"
    , flagNumericVersion $ set $ showVersion version <> "\n"
    ]


sharedFlags :: [Flag Common]
sharedFlags =
    [ valued ["config", "c"] "FILE" "Config file (default: $XDG_CONFIG_HOME/larp-tools/config.toml)" filePath $
        \v s -> s {configFile = Just v}
    , valued ["host", "h"] "ID" "The configured host to use (default: the config's default-host)" (fmap HostId . nonEmptyText) $
        \v s -> s {selectedHost = Just v}
    , flagBool ["verbose", "v"] (\on s -> s {verbosity = if on then Verbose else Quiet}) "Log each request to stderr"
    , valued
        ["color"]
        "auto|always|never"
        "Colour the report's FAIL (red), WARN (yellow), OK (green) and the one thing to look at (magenta): auto, the default, only on a terminal and not when NO_COLOR is set; always; never. The words are the same; --json, -v logs and files are never coloured"
        colourChoice
        $ \v s -> s {colour = v}
    ]


-- | A flag over a part of a larger value.
onPart :: (whole -> part) -> (part -> whole -> whole) -> Flag part -> Flag whole
onPart get set f = f {flagValue = onUpdate get set f.flagValue}


onUpdate :: (whole -> part) -> (part -> whole -> whole) -> Update part -> Update whole
onUpdate get set update raw whole = (`set` whole) <$> update raw (get whole)
