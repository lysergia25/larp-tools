-- | The command line.
module LarpTools.CliTest
    ( tests
    ) where

import Control.Monad (void)
import Data.Maybe (isJust)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import LarpTools.Assert (assertLeft, assertRight)
import LarpTools.Cli (Command (..), DoctorScope (..), Invocation (..), Parsed (..), WatchOptions (..), parseArgs, parseTime)
import LarpTools.Forge.Types (ForgeNumber (..), HostId (..))
import LarpTools.Log (Verbosity (..))


tests :: TestTree
tests =
    testGroup
        "Cli"
        [ testCase "doctor with its options" $ do
            parsed <- assertRight $ parseArgs ["doctor", "--config", "x.toml", "--verbose", "--host", "k"]
            parsed
                @?= Run
                    Invocation
                        { configFile = Just "x.toml"
                        , selectedHost = Just $ HostId "k"
                        , verbosity = Verbose
                        , command = Doctor SelectedHost
                        }
        , testCase "doctor with defaults" $ do
            parsed <- assertRight $ parseArgs ["doctor"]
            parsed
                @?= Run
                    Invocation
                        { configFile = Nothing
                        , selectedHost = Nothing
                        , verbosity = Quiet
                        , command = Doctor SelectedHost
                        }
        , testCase "doctor --all-hosts; with --host it is a usage error" $ do
            parsed <- assertRight $ parseArgs ["doctor", "--all-hosts"]
            (.command) <$> invocationOf parsed @?= Just (Doctor AllHosts)
            void (assertLeft (parseArgs ["doctor", "--all-hosts", "--host", "k"]))
        , testCase "watch with its options and thread numbers" $ do
            parsed <- assertRight $ parseArgs ["watch", "--wait", "300", "--watchlist", "w.txt", "--since", "2026-12-08T11:05:00+01:00", "1783", "12"]
            (.command) <$> invocationOf parsed
                @?= Just
                    ( Watch
                        WatchOptions
                            { waitSeconds = Just 300
                            , watchlistFile = Just "w.txt"
                            , sinceTime = parseTime "2026-12-08T10:05:00Z"
                            , extra = [ForgeNumber 1783, ForgeNumber 12]
                            }
                    )
            bare <- assertRight $ parseArgs ["watch"]
            (.command) <$> invocationOf bare @?= Just (Watch $ WatchOptions Nothing Nothing Nothing [])
        , testCase "watch refuses a zero wait, a bad time and a thread that is not a number" $ do
            _ <- assertLeft $ parseArgs ["watch", "--wait", "0"]
            _ <- assertLeft $ parseArgs ["watch", "--since", "yesterday"]
            void (assertLeft (parseArgs ["watch", "12x"]))
        , testCase "times with Z and with an offset" $ do
            parseTime "2026-12-08T11:05:00+01:00" @?= parseTime "2026-12-08T10:05:00Z"
            isJust (parseTime "2026-12-08T10:05:00Z") @?= True
            parseTime "2026-12-08" @?= Nothing
        , testCase "no command and an unknown command are usage errors" $ do
            _ <- assertLeft $ parseArgs []
            void (assertLeft (parseArgs ["bogus"]))
        , testCase "help and version print instead of running" $ do
            help <- assertRight $ parseArgs ["--help"]
            version <- assertRight $ parseArgs ["--version"]
            (isText help, isText version) @?= (True, True)
        ]
  where
    invocationOf = \case
        Run invocation -> Just invocation
        ShowText _ -> Nothing
    isText = \case
        ShowText _ -> True
        Run _ -> False
