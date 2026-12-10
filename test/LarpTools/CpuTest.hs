{- | The CPU policy: the placement for each choice and game state (pure),
CPU lists read and written, the command a placement makes, and the real
game check's answers from a program's exit.
-}
module LarpTools.CpuTest
    ( tests
    ) where

import Effectful (runEff)
import Hedgehog (forAll, property, (===))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Cpu
    ( CoreChoice (..)
    , CpuSet
    , Cpus (..)
    , GameState (..)
    , Placement (..)
    , Why (..)
    , decidePlacement
    , describePlacement
    , gameState
    , parseCoreChoice
    , parseCpuSet
    , placeCommand
    , renderCoreChoice
    , renderCpuSet
    , runMachineIO
    )
import LarpTools.Scripts (writeExecutable)


set :: T.Text -> CpuSet
set = either (error . T.unpack) id . parseCpuSet


-- | A 32-thread hybrid CPU (16 efficiency cores) and one without.
hybrid, plain :: Cpus
hybrid = Cpus {online = set "0-31", efficient = Just $ set "16-31"}
plain = Cpus {online = set "0-7", efficient = Nothing}


tests :: TestTree
tests =
    testGroup
        "Cpu"
        [ testCase "auto: efficiency cores at nice 19 while the game runs, every core when it does not" $ do
            decidePlacement AutoCores GameRuns hybrid @?= Placement (Just $ set "16-31") (Just 19) 16 ForTheGame
            decidePlacement AutoCores GameIdle hybrid @?= Placement Nothing Nothing 32 NoGame
        , testCase "auto: a check that cannot tell keeps to the efficiency cores" $
            decidePlacement AutoCores (GameUnknown "no check") hybrid @?= Placement (Just $ set "16-31") (Just 19) 16 (Unknown "no check")
        , testCase "without efficiency cores: every core at nice 19 for the game" $
            decidePlacement AutoCores GameRuns plain @?= Placement Nothing (Just 19) 8 ForTheGame
        , testCase "asked: all, e and a list win over the game" $ do
            decidePlacement AllCores GameRuns hybrid @?= Placement Nothing Nothing 32 Asked
            decidePlacement EfficiencyCores GameIdle hybrid @?= Placement (Just $ set "16-31") (Just 19) 16 Asked
            decidePlacement (TheseCpus $ set "0-3,8") GameRuns hybrid @?= Placement (Just $ set "0-3,8") Nothing 5 Asked
        , testCase "the command: nice, then taskset, then the program" $ do
            placeCommand (Placement (Just $ set "16-31") (Just 19) 16 ForTheGame) "cargo" ["build"]
                @?= ("nice", ["-n", "19", "taskset", "-c", "16-31", "cargo", "build"])
            placeCommand (Placement Nothing Nothing 32 NoGame) "cargo" ["build"] @?= ("cargo", ["build"])
            placeCommand (Placement (Just $ set "2") Nothing 1 Asked) "x" [] @?= ("taskset", ["-c", "2", "x"])
        , testCase "said for a person" $ do
            describePlacement (Placement (Just $ set "16-31") (Just 19) 16 ForTheGame) @?= "CPUs 16-31 at nice 19, 16 jobs (the game is running)"
            assertContains "every CPU, 32 jobs" $ describePlacement (Placement Nothing Nothing 32 NoGame)
        , testCase "CPU lists: ranges, singles, any order, repeats once" $ do
            renderCpuSet (set "16-31") @?= "16-31"
            renderCpuSet (set "7,0-3,3,5") @?= "0-3,5,7"
            assertContains "high to low" =<< assertLeft (parseCpuSet "5-2")
            assertContains "not a CPU number" =<< assertLeft (parseCpuSet "a")
            assertContains "not a CPU number" =<< assertLeft (parseCpuSet "1,,2")
            -- at most five digits: a longer number is refused, not read
            assertContains "not a CPU number" =<< assertLeft (parseCpuSet "123456")
            (renderCpuSet <$> parseCpuSet "99999") @?= Right "99999"
            assertContains "auto, all, e" =<< assertLeft (parseCoreChoice "p")
            (renderCoreChoice <$> parseCoreChoice "0-7,16") @?= Right "0-7,16"
        , testProperty "a CPU list written and read back is itself" $ property $ do
            cpus <- forAll $ Gen.list (Range.linear 1 40) $ Gen.integral (Range.linear 0 63)
            let raw = T.intercalate "," $ map (T.pack . show) (cpus :: [Int])
            s <- either (fail . T.unpack) pure $ parseCpuSet raw
            parseCpuSet (renderCpuSet s) === Right s
        , testCase "the real game check: exit 0 runs, 1 does not, else unknown" $
            withSystemTempDirectory "cpu" $ \dir -> do
                let script code = do
                        let path = dir </> ("check-" <> show code)
                        writeExecutable path $ "#!/bin/sh\nexit " <> show code <> "\n"
                        pure path
                running <- script (0 :: Int)
                idle <- script 1
                odd' <- script 7
                (runEff . runMachineIO (Just running)) gameState >>= (@?= GameRuns)
                (runEff . runMachineIO (Just idle)) gameState >>= (@?= GameIdle)
                (runEff . runMachineIO (Just odd')) gameState >>= (@?= GameUnknown "the game check exited 7")
                (runEff . runMachineIO Nothing) gameState >>= \case
                    GameUnknown why -> assertContains "game-running" why
                    other -> fail $ show other
                (runEff . runMachineIO (Just $ dir </> "missing")) gameState >>= \case
                    GameUnknown why -> assertContains "did not run" why
                    other -> fail $ show other
        , testCase "parsing the choices" $ do
            assertRight (parseCoreChoice "auto") >>= (@?= AutoCores)
            assertRight (parseCoreChoice "all") >>= (@?= AllCores)
            assertRight (parseCoreChoice "e") >>= (@?= EfficiencyCores)
        ]
