{- | The module rules (AGENTS.md, "Module rules") as checks over the
source tree: every @X.Internal@ module is fenced in @.hlint.yaml@ (which
the flake's hlint check enforces).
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
