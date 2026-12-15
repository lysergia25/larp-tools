{- | The module rules (docs/agents/architecture.md, "Module rules") as checks over the
source tree: every @X.Internal@ module is fenced in @.hlint.yaml@ (which
the flake's hlint check enforces), and the executable's Main stays a
dispatch table: short, importing only the runners, the command line and
the exit. One law of docs/agents/cli.md is a source rule too: a wait
sleeps only through the clock, never on a @threadDelay@ of its own.
-}
module ModuleRulesTest
    ( tests
    ) where

import Data.Char (isAlphaNum)
import Data.List (sort)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (dropExtension, splitDirectories, takeExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import LarpTools.Assert (lawCase)

import Data.Text qualified as T
import Data.Text.IO qualified as T


-- | The checks, on the real tree and on decoys.
tests :: TestTree
tests =
    testGroup
        "Module rules"
        [ testCase "every Internal module has its hlint fence" $ do
            modules <- sourceModules "src"
            config <- T.readFile ".hlint.yaml"
            unfenced modules config @?= []
        , testCase "Main is a dispatch table" $ do
            text <- T.readFile mainModule
            mainProblems text @?= []
        , testCase "a long Main, or one that imports a command's code, is found; a dispatch table passes" $ do
            let table = T.unlines ["module Console.LarpTools.Main (run) where", "import Data.Text qualified as T", "import Console.LarpTools.Command.Watch qualified as Watch", "import Console.LarpTools.Exit (usageError)", "import LarpTools.Cli (parseArgs)", "import LarpTools.Cli.Types (Command (..))"]
            mainProblems table @?= []
            mainProblems (table <> T.unlines (replicate 150 "-- padding")) @?= ["Main has 156 lines, more than 150: move code to the runners"]
            mainProblems (table <> "import LarpTools.Watch (watchOnce)\nimport Console.LarpTools.Stack (runForge)\n")
                @?= [ "Main imports LarpTools.Watch: only runners (Console.LarpTools.Command.*), Console.LarpTools.Exit, LarpTools.Cli and LarpTools.Cli.Types"
                    , "Main imports Console.LarpTools.Stack: only runners (Console.LarpTools.Command.*), Console.LarpTools.Exit, LarpTools.Cli and LarpTools.Cli.Types"
                    ]
        , lawCase "waits sleep only through the clock (LarpTools.Forge.Http.systemClock)" Nothing $ do
            files <- sourceTexts
            pure
                [ T.pack path <> " calls threadDelay: wait through the clock, ending on an event or a check"
                | path <- sleepers files
                , path `notElem` map fst knownSleepers
                ]
        , testGroup
            "known sleeps outside the clock"
            [ lawCase path (Just why) $ (\files -> [T.pack path <> " calls threadDelay" | path `elem` sleepers files]) <$> sourceTexts
            | (path, why) <- knownSleepers
            ]
        , testCase "a sleep outside the clock is found, qualified or not; the clock's own, a longer name and none pass" $
            sleepers
                [ ("src/A.hs", "pause = Conc.threadDelay 5")
                , ("src/B.hs", "import Control.Concurrent (threadDelay)\nwait = threadDelay 1")
                , (sleepAllowedIn, "sleep = threadDelay 1")
                , ("src/C.hs", "threadDelayed = id")
                , ("src/D.hs", "pure ()")
                ]
                @?= ["src/A.hs", "src/B.hs"]
        , testCase "a missing or loosened fence is found; a fenced one passes" $ do
            let modules = ["A.B", "A.B.Internal", "A.B.Internal.C", "D.Internal.E", "F"]
                fence = "    - {name: [A.B.Internal, A.B.Internal.**], within: [A.B, A.B.**]}\n"
                loose = "    - {name: [D.Internal, D.Internal.**], within: [D, D.**, F]}\n"
            unfenced modules fence @?= ["D"]
            unfenced modules (fence <> loose) @?= ["D"]
            unfenced (filter (/= "D.Internal.E") modules) fence @?= []
        ]


-- | The owners (X of @X.Internal@) of the Internal modules whose fence is
-- not in the hlint config exactly: the Internal tree only within X and
-- X's modules.
unfenced :: [Text] -> Text -> [Text]
unfenced modules config = [owner | owner <- owners, fence owner `notElem` fences]
  where
    owners = sort $ unique $ mapMaybe internalOwner modules
    fences = map T.strip $ T.lines config
    fence owner =
        "- {name: ["
            <> owner
            <> ".Internal, "
            <> owner
            <> ".Internal.**], within: ["
            <> owner
            <> ", "
            <> owner
            <> ".**]}"
    unique = foldr (\x acc -> if x `elem` acc then acc else x : acc) []


-- | The executable's Main.
mainModule :: FilePath
mainModule = "src/Console/LarpTools/Main.hs"


-- | Why a Main is not a dispatch table: more than 150 lines, or an
-- import of this package's modules other than the runners, the exit,
-- and the command line.
mainProblems :: Text -> [Text]
mainProblems text =
    ["Main has " <> T.pack (show size) <> " lines, more than 150: move code to the runners" | size > 150]
        <> [ "Main imports " <> m <> ": only runners (Console.LarpTools.Command.*), Console.LarpTools.Exit, LarpTools.Cli and LarpTools.Cli.Types"
           | m <- imported
           , ours m
           , not $ allowed m
           ]
  where
    size = length $ T.lines text
    imported = [T.takeWhile (\c -> c /= ' ' && c /= '(') rest | line <- T.lines text, Just rest <- [T.stripPrefix "import " line]]
    ours m = any (`T.isPrefixOf` m) ["LarpTools.", "Console."] || m == "LarpTools"
    allowed m =
        "Console.LarpTools.Command." `T.isPrefixOf` m
            || m `elem` ["Console.LarpTools.Exit", "LarpTools.Cli", "LarpTools.Cli.Types"]


-- | X, for a module @X.Internal@ or @X.Internal.Y@.
internalOwner :: Text -> Maybe Text
internalOwner name = case T.breakOn ".Internal" name of
    (owner, rest)
        | not (T.null owner)
        , rest == ".Internal" || ".Internal." `T.isPrefixOf` rest ->
            Just owner
    _ -> Nothing


-- | The modules under a source folder, by name.
sourceModules :: FilePath -> IO [Text]
sourceModules root = map toName <$> sourceFiles root
  where
    toName path = T.intercalate "." $ map T.pack $ drop 1 $ splitDirectories $ dropExtension path


-- | The Haskell files under a folder, by path.
sourceFiles :: FilePath -> IO [FilePath]
sourceFiles dir = do
    entries <- listDirectory dir
    concat
        <$> mapM
            ( \e -> do
                let path = dir </> e
                isDir <- doesDirectoryExist path
                if isDir
                    then sourceFiles path
                    else pure [path | takeExtension path == ".hs"]
            )
            entries


-- | The one place a wait may sleep: the system clock's @sleep@
-- ("LarpTools.Forge.Http".systemClock), which request spacing and the
-- retries wait through; tests give the client a fake clock instead.
sleepAllowedIn :: FilePath
sleepAllowedIn = "src/LarpTools/Forge/Http.hs"


-- | The files outside the clock that already sleep, and why.
knownSleepers :: [(FilePath, String)]
knownSleepers =
    [("src/Console/LarpTools/Command/Watch.hs", "watch --wait pauses with its own threadDelay, not the clock")]


-- | The files, of those given with their text, that call @threadDelay@
-- outside the clock: a wait there would end after a fixed sleep, not on
-- an event or a check. Matches the name as a whole word, qualified or
-- not, comments included.
sleepers :: [(FilePath, Text)] -> [FilePath]
sleepers files = [path | (path, text) <- files, path /= sleepAllowedIn, "threadDelay" `elem` identifiers text]
  where
    identifiers = filter (not . T.null) . T.split (\c -> not (isAlphaNum c || c == '_' || c == '\''))


-- | Each source file under @src/@ with its text.
sourceTexts :: IO [(FilePath, Text)]
sourceTexts = sourceFiles "src" >>= mapM (\path -> (path,) <$> T.readFile path)
