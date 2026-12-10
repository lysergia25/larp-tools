-- | The command line.
module LarpTools.CliTest
    ( tests
    ) where

import Control.Monad (void)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import LarpTools.Assert (assertLeft, assertRight)
import LarpTools.Cli (Command (..), DoctorScope (..), Invocation (..), Parsed (..), parseArgs)
import LarpTools.Forge.Types (HostId (..))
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
