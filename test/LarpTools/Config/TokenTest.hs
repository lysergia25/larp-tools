{- | Reading the token: from the environment, and from gh. (The
zshrc-local origin is not run here: it would source the real
~/.zshrc.local; @doctor@ exercises it. gh is a script of the test's own,
so the real gh and its logins are never asked.)
-}
module LarpTools.Config.TokenTest
    ( tests
    ) where

import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import System.Directory (getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.ByteString.Base64 qualified as Base64
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as T

import LarpTools.Assert (assertContains, assertLeft, assertNotContains, assertRight)
import LarpTools.Config.Token
    ( EnvVar (..)
    , GhAccount (..)
    , Token
    , TokenError (..)
    , TokenFound (..)
    , TokenOrigin (..)
    , TokenSource (..)
    , describeTokenError
    , describeTokenFound
    , gitAuth
    , gitAuthEnvironment
    , readGhToken
    , readToken
    )


tests :: TestTree
tests =
    testGroup
        "Token"
        [ testCase "a set variable is found, with its origin" $ do
            setEnv var "value"
            (_, found) <- assertRight =<< readToken (FromEnvVar (EnvVar $ T.pack var) (FromEnv :| []))
            found @?= FoundInEnv (EnvVar $ T.pack var) FromEnv
        , testCase "an unset variable is an error naming it" $ do
            unsetEnv unset
            errs <- assertLeft . fmap snd =<< readToken (FromEnvVar (EnvVar $ T.pack unset) (FromEnv :| []))
            errs @?= TokenUnset FromEnv (EnvVar $ T.pack unset) :| []
        , testCase "an empty variable counts as unset" $ do
            setEnv empty ""
            void $ assertLeft . fmap snd =<< readToken (FromEnvVar (EnvVar $ T.pack empty) (FromEnv :| []))
        , testCase "gh: the token it prints, asked with an argv for the account, prompts off, without GH_TOKEN" $
            withGh "printf 'gho_fake123\\n'" $ \gh calls -> do
                setEnv "GH_TOKEN" "env-token-gh-must-not-see"
                token <- readGhToken gh account
                unsetEnv "GH_TOKEN"
                tokenBytes token @?= Right "gho_fake123"
                recorded <- T.readFile calls
                assertContains "argv: auth token --hostname github.com --user lysergia25\n" recorded
                assertContains "prompt: 1\n" recorded
                assertNotContains "env-token-gh-must-not-see" recorded
                assertNotContains "gho_fake123" $ describeTokenFound (FoundInGh account)
        , testCase "gh: not logged in to the account is an error naming gh auth login" $
            withGh "echo 'no oauth token found' >&2; exit 1" $ \gh _ -> do
                err <- assertLeft . tokenBytes =<< readGhToken gh account
                err @?= GhNoToken account 1
                assertContains "run gh auth login --hostname github.com and log in as lysergia25" $ describeTokenError err
                assertNotContains "no oauth token" $ describeTokenError err
        , testCase "gh: an empty answer is no token" $
            withGh "true" $ \gh _ -> do
                err <- assertLeft . tokenBytes =<< readGhToken gh account
                err @?= GhNoToken account 0
        , testCase "gh: a missing program says to install gh" $
            readGhToken "/nonexistent/gh" account >>= \case
                Left err@(GhUnavailable _) -> assertContains "gh auth login" $ describeTokenError err
                other -> assertFailure $ "expected GhUnavailable, got " <> show (tokenBytes other)
        ]
  where
    var = "LARP_TOOLS_TEST_TOKEN_SET"
    unset = "LARP_TOOLS_TEST_TOKEN_UNSET"
    empty = "LARP_TOOLS_TEST_TOKEN_EMPTY"
    account = GhAccount {hostname = "github.com", user = "lysergia25"}


-- | A gh of the test's own: it records its argv, whether prompts are off
-- and the token variables it sees in a file, then runs the body.
withGh :: String -> (FilePath -> FilePath -> IO a) -> IO a
withGh body action = withSystemTempDirectory "fake-gh" $ \dir -> do
    let gh = dir </> "gh"
        calls = dir </> "calls"
    writeFile gh $
        unlines
            [ "#!/bin/sh"
            , "{ echo \"argv: $*\"; echo \"prompt: $GH_PROMPT_DISABLED\"; echo \"token: $GH_TOKEN$GITHUB_TOKEN\"; } > " <> calls
            , body
            ]
    getPermissions gh >>= setPermissions gh . setOwnerExecutable True
    action gh calls


-- | A read token's text as git's push header would carry it (the one way
-- the suite can see a token: it has no accessor).
tokenBytes :: Either TokenError Token -> Either TokenError Text
tokenBytes = fmap $ \token -> case gitAuthEnvironment (gitAuth "r" "u" token) of
    [_, _, (_, value)] ->
        either (const "undecodable") (T.drop 2 . TE.decodeUtf8) $
            Base64.decode $
                TE.encodeUtf8 $
                    T.drop (T.length "Authorization: Basic ") (T.pack value)
    _ -> "unexpected"
