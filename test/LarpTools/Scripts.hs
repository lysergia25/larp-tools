{- | Scripts the tests run as programs. A script this process wrote and
then executes can fail with "Text file busy" (ETXTBSY) while another test
thread forks: the child inherits the still-open write handle. So the text
goes to a side file and @install@ (another process) makes the program.
-}
module LarpTools.Scripts
    ( writeExecutable
    ) where

import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory)
import System.Process.Typed (proc, runProcess_)


-- | A program at the path, with this text, executable by its owner.
writeExecutable :: FilePath -> String -> IO ()
writeExecutable path text = do
    createDirectoryIfMissing True $ takeDirectory path
    let source = path <> ".text"
    writeFile source text
    runProcess_ $ proc "install" ["-m", "755", source, path]
