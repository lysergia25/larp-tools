{- | The committed mutate plans (@test/mutants/*.toml@) against the tree:
each is read as @mutate@ reads it, and each mutant's edit is worked out
against its file as @mutate@ does before anything runs, so a plan whose
code has moved on fails here and not only when someone runs it.
-}
module LarpTools.Mutate.PlansTest
    ( tests
    ) where

import Control.Monad (forM)
import Data.ByteString (ByteString)
import Data.Functor.Identity (runIdentity)
import Data.List (sort)
import Data.Text (Text)
import System.Directory (doesFileExist, listDirectory)
import System.FilePath (takeExtension, (</>))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Data.ByteString qualified as BS
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Assert (assertContains)
import LarpTools.Mutate.Plan
    ( Mutant (..)
    , Plan (..)
    , Refusal (..)
    , applyMutant
    , describeRefusal
    , parsePlan
    , planFolder
    , renderMutantId
    , sourcePath
    )


-- | Why a plan would not run as it is written.
data Stale
    = -- | @mutate@ refuses the plan itself, for these reasons.
      PlanRefused [Text]
    | -- | @mutate@ refuses this mutant against its file.
      MutantRefused Mutant Refusal
    deriving stock (Eq, Show)


-- | What @mutate@ would refuse in the plan at this path, given its text and
-- a reader of files ('Nothing': no such file).
staleIn :: (Monad m) => (FilePath -> m (Maybe ByteString)) -> FilePath -> Text -> m [Stale]
staleIn readSource planPath text = case parsePlan text of
    Left problems -> pure [PlanRefused problems]
    Right plan -> fmap concat $ forM (NE.toList plan.mutants) $ \m -> do
        bytes <- readSource $ planFolder planPath plan </> sourcePath m.file
        pure [MutantRefused m r | Left r <- [applyMutant m bytes]]


-- | One line per problem, naming the plan, the mutant and its file.
describeStale :: FilePath -> Stale -> Text
describeStale planPath = \case
    PlanRefused problems -> T.intercalate "\n  " $ (T.pack planPath <> ": the plan is refused:") : problems
    MutantRefused m r -> T.pack planPath <> ": " <> describeRefusal m r


-- | The mutant's id and file and the refusal, for comparing.
named :: Stale -> Either [Text] (Text, FilePath, Refusal)
named = \case
    PlanRefused problems -> Left problems
    MutantRefused m r -> Right (renderMutantId m.mutantId, sourcePath m.file, r)


-- | The file's bytes from disk, as @mutate@ reads the original's.
readFromDisk :: FilePath -> IO (Maybe ByteString)
readFromDisk path = do
    exists <- doesFileExist path
    if exists then Just <$> BS.readFile path else pure Nothing


plansFolder :: FilePath
plansFolder = "test/mutants"


tests :: TestTree
tests =
    testGroup
        "Mutate plans in test/mutants"
        [ testCase "every mutant's from occurs exactly once in its file" $ do
            plans <- sort . filter ((== ".toml") . takeExtension) <$> listDirectory plansFolder
            assertBool ("no plans in " <> plansFolder) $ not $ null plans
            problems <- fmap concat $ forM plans $ \name -> do
                let path = plansFolder </> name
                text <- T.readFile path
                map (describeStale path) <$> staleIn readFromDisk path text
            case problems of
                [] -> pure ()
                _ -> assertFailure $ T.unpack $ T.unlines $ "stale mutate plans: repair each mutant's from and to, or remove it" : problems
        , testCase "a from absent from its file, one there twice, a missing file and a refused plan are found; a from there once passes" $ do
            map named (check planted)
                @?= [ Right ("absent", "src/A.hs", FromCount 0)
                    , Right ("twice", "src/A.hs", FromCount 2)
                    , Right ("not-in-b", "src/B.hs", FromCount 0)
                    , Right ("no-file", "src/C.hs", FileMissing)
                    ]
            case check $ planted <> "frm = \"x\"\n" of
                [PlanRefused problems] -> assertContains "frm" $ T.unlines problems
                other -> assertFailure $ "the plan refused, not " <> show (map named other)
        , testCase "a stale mutant is named with its plan, its id and its file" $
            case check planted of
                stale : _ -> do
                    let said = describeStale "plans/p.toml" stale
                    mapM_ (`assertContains` said) ["plans/p.toml", "mutant absent", "src/A.hs"]
                [] -> assertFailure "the planted mutants found nothing"
        ]
  where
    -- the plan's folder is its file's parent, so files are read from there
    tree =
        Map.fromList
            [ ("plans/../src/A.hs", "x = once\ny = twice twice\n")
            , ("plans/../src/B.hs", "z = elsewhere\n")
            ]
    check = runIdentity . staleIn (pure . (`Map.lookup` tree)) "plans/p.toml"
    planted =
        T.unlines $
            ["folder = \"..\"", "test = [\"sh\", \"test.sh\"]"]
                <> concat
                    [ ["[[mutant]]", "id = \"" <> i <> "\"", "file = \"" <> f <> "\"", "from = \"" <> from <> "\"", "to = \"changed\""]
                    | (i, f, from) <-
                        [ ("absent", "src/A.hs", "nowhere")
                        , ("once", "src/A.hs", "once")
                        , ("twice", "src/A.hs", "twice")
                        , ("not-in-b", "src/B.hs", "once")
                        , ("no-file", "src/C.hs", "once")
                        , ("once-in-b", "src/B.hs", "elsewhere")
                        ]
                    ]
