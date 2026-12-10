{- | The files the command line names, read on a scratch folder: each way
one cannot be used is its own error, named with the file's flag and path,
beside a file that reads.
-}
module LarpTools.InputTest
    ( tests
    ) where

import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Data.ByteString qualified as BS

import LarpTools.Assert (assertContains, assertNotContains)
import LarpTools.IOProblem (IOProblem (..))
import LarpTools.Input (InputError (..), InputFile (..), describeInputError, readInputBody, readInputBytes, readInputText)


tests :: TestTree
tests =
    testGroup
        "Input"
        [ testCase "missing, a folder, not UTF-8 and empty are each named; a good file reads" $
            withSystemTempDirectory "input" $ \dir -> do
                let file name = InputFile {what = "the body file", flag = "--body", path = dir </> name}
                BS.writeFile (dir </> "good.md") "hello\n"
                BS.writeFile (dir </> "latin1.md") "caf\xe9\n"
                BS.writeFile (dir </> "blank.md") "  \n\n"
                -- Positive controls.
                readInputBody (file "good.md") >>= (@?= Right "hello\n")
                readInputText (file "blank.md") >>= (@?= Right "  \n\n")
                readInputBytes (file "latin1.md") >>= (@?= Right "caf\xe9\n")
                readInputText (file "gone.md") >>= (@?= Left (InputUnreadable (file "gone.md") Missing))
                readInputText (InputFile "the body file" "--body" dir) >>= (@?= Left (InputUnreadable (InputFile "the body file" "--body" dir) WrongKind))
                readInputText (file "latin1.md") >>= (@?= Left (InputNotUtf8 (file "latin1.md")))
                readInputBody (file "blank.md") >>= (@?= Left (InputEmpty (file "blank.md")))
        , testCase "a message names the file, its flag, why, and what to do; no library text" $ do
            let file = InputFile {what = "the body file", flag = "BODY", path = "/x/b.md"}
                missing = describeInputError $ InputUnreadable file Missing
            missing @?= "cannot read the body file /x/b.md (BODY): it does not exist; check the path"
            mapM_ (`assertNotContains` missing) ["openFile", "openBinaryFile", "No such file"]
            assertContains "save it as UTF-8" $ describeInputError $ InputNotUtf8 file
            assertContains "is empty; write the text first" $ describeInputError $ InputEmpty file
            assertContains "is not valid: not JSON" $ describeInputError $ InputInvalid file "not JSON"
        ]
