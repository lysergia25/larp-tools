{- | The module rules (docs/agents/architecture.md, "Module rules") as checks over the
source tree: every @X.Internal@ module is fenced in @.hlint.yaml@ (which
the flake's hlint check enforces), and the executable's Main stays a
dispatch table: short, importing only the runners, the command line and
the exit.
-}
module ModuleRulesTest
    ( tests
    ) where

import Data.List (sort)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import System.Directory (doesDirectoryExist, listDirectory)
import System.FilePath (dropExtension, splitDirectories, takeExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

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
sourceModules root = map toName <$> go root
  where
    go dir = do
        entries <- listDirectory dir
        concat
            <$> mapM
                ( \e -> do
                    let path = dir </> e
                    isDir <- doesDirectoryExist path
                    pure' isDir path
                )
                entries
    pure' isDir path
        | isDir = go path
        | takeExtension path == ".hs" = pure [path]
        | otherwise = pure []
    toName path = T.intercalate "." $ map T.pack $ drop 1 $ splitDirectories $ dropExtension path
