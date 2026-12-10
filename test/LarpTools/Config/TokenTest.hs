{- | Reading the token from the environment. (The zshrc-local origin is not
run here: it would source the real ~/.zshrc.local; @doctor@ exercises it.)
-}
module LarpTools.Config.TokenTest
    ( tests
    ) where

import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty (..))
import System.Environment (setEnv, unsetEnv)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import LarpTools.Assert (assertLeft, assertRight)
import LarpTools.Config.Token (EnvVar (..), TokenError (..), TokenOrigin (..), readToken)


tests :: TestTree
tests =
    testGroup
        "Token"
        [ testCase "a set variable is found, with its origin" $ do
            setEnv var "value"
            (_, origin) <- assertRight =<< readToken (EnvVar "LARP_TOOLS_TEST_TOKEN_SET") (FromEnv :| [])
            origin @?= FromEnv
        , testCase "an unset variable is an error naming it" $ do
            unsetEnv unset
            errs <- assertLeft . fmap snd =<< readToken (EnvVar "LARP_TOOLS_TEST_TOKEN_UNSET") (FromEnv :| [])
            errs @?= TokenUnset FromEnv (EnvVar "LARP_TOOLS_TEST_TOKEN_UNSET") :| []
        , testCase "an empty variable counts as unset" $ do
            setEnv empty ""
            void $ assertLeft . fmap snd =<< readToken (EnvVar "LARP_TOOLS_TEST_TOKEN_EMPTY") (FromEnv :| [])
        ]
  where
    var = "LARP_TOOLS_TEST_TOKEN_SET"
    unset = "LARP_TOOLS_TEST_TOKEN_UNSET"
    empty = "LARP_TOOLS_TEST_TOKEN_EMPTY"
