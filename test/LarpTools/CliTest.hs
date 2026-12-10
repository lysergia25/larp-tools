-- | The command line.
module LarpTools.CliTest
    ( tests
    ) where

import Control.Monad (void)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import LarpTools.Assert (assertLeft, assertRight)
import LarpTools.Cli (Command (..), Invocation (..), Parsed (..), parseArgs)
import LarpTools.Log (Verbosity (..))


tests :: TestTree
tests =
    testGroup
        "Cli"
        [ testCase "doctor with its options" $ do
            parsed <- assertRight $ parseArgs ["doctor", "--config", "x.toml", "--verbose"]
            parsed @?= Run Invocation {configFile = Just "x.toml", verbosity = Verbose, command = Doctor}
        , testCase "doctor with defaults" $ do
            parsed <- assertRight $ parseArgs ["doctor"]
            parsed @?= Run Invocation {configFile = Nothing, verbosity = Quiet, command = Doctor}
        , testCase "no command and an unknown command are usage errors" $ do
            _ <- assertLeft $ parseArgs []
            void (assertLeft (parseArgs ["bogus"]))
        , testCase "help and version print instead of running" $ do
            help <- assertRight $ parseArgs ["--help"]
            version <- assertRight $ parseArgs ["--version"]
            (isText help, isText version) @?= (True, True)
        ]
  where
    isText = \case
        ShowText _ -> True
        Run _ -> False
