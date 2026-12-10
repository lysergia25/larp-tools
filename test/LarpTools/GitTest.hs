{- | The real git interpreter on a scratch repository: ancestry and tree
comparison answer yes and no as git's exit codes say, the inputs folder
is left out of the comparison, and a missing commit is a failure, not a
"no".
-}
module LarpTools.GitTest
    ( tests
    ) where

import Effectful (runEff)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (proc, readProcessStdout_, runProcess_, setWorkingDir)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.Text qualified as T

import LarpTools.Assert (assertRight)
import LarpTools.Build (fullSha)
import LarpTools.Forge.Types (Sha, mkSha, renderSha)
import LarpTools.Git (GitFailure (..), isAncestor, runGitProcess, sameTreeOutside)


tests :: TestTree
tests =
    testGroup
        "Git"
        [ testCase "isAncestor and sameTreeOutside on a scratch repository; a missing commit fails" $
            withSystemTempDirectory "git-test" $ \repo -> do
                let git args = runProcess_ $ setWorkingDir repo $ proc "git" $ ["-c", "user.name=t", "-c", "user.email=t@t"] <> args
                    write path text = do
                        createDirectoryIfMissing True (repo </> takeDir path)
                        writeFile (repo </> path) text
                    commit message = do
                        git ["add", "-A"]
                        git ["commit", "-q", "-m", message]
                        head' <- readProcessStdout_ $ setWorkingDir repo $ proc "git" ["rev-parse", "HEAD"]
                        assertRight $ mkSha $ T.strip $ T.pack $ LBC.unpack head'
                git ["init", "-q", "-b", "main"]
                write "play.txt" "play\n"
                write ".github/fork-release/release.env" "one\n"
                first' <- commit "inputs"
                write ".github/fork-release/release.env" "two\n"
                second' <- commit "inputs (update)"
                write "play.txt" "changed\n"
                changed <- commit "play changed"
                git ["checkout", "-q", "--detach", T.unpack $ renderSha first']
                write ".github/fork-release/release.env" "sibling\n"
                sibling <- commit "sibling"
                let ask :: Sha -> Sha -> IO (Either GitFailure Bool, Either GitFailure Bool, Either GitFailure Bool)
                    ask a b =
                        runEff $
                            runGitProcess [] $
                                (,,)
                                    <$> isAncestor repo a b
                                    <*> sameTreeOutside repo a b [".github/fork-release"]
                                    <*> sameTreeOutside repo a b []
                ask first' second' >>= (@?= (Right True, Right True, Right False))
                ask second' first' >>= (@?= (Right False, Right True, Right False))
                ask sibling second' >>= (@?= (Right False, Right True, Right False))
                ask first' changed >>= (@?= (Right True, Right False, Right False))
                (missing, _, _) <- ask (fullSha "deadbeef") second'
                case missing of
                    Left (GitFailed code _) -> code @?= 128
                    other -> fail $ show other
        ]
  where
    takeDir = reverse . drop 1 . dropWhile (/= '/') . reverse
