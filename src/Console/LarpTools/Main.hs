{- | The executable: parse the command line and hand the invocation to its
command's runner ("Console.LarpTools.Command.*"). Nothing else lives
here: each runner reads what its command needs, builds its interpreters
("Console.LarpTools.Stack"), prints, and exits (0 done, 1 a check or the
command failed, 2 usage or config; each command's own codes come from a
total function over its error type).
-}
module Console.LarpTools.Main
    ( run
    ) where

import System.Environment (getArgs)

import Data.Text qualified as T

import Console.LarpTools.Command.Comment qualified as Comment
import Console.LarpTools.Command.Doctor qualified as Doctor
import Console.LarpTools.Command.FetchBase qualified as FetchBase
import Console.LarpTools.Command.LogRemoval qualified as LogRemoval
import Console.LarpTools.Command.Mutate qualified as Mutate
import Console.LarpTools.Command.Package qualified as Package
import Console.LarpTools.Command.Publish qualified as Publish
import Console.LarpTools.Command.PullOpen qualified as PullOpen
import Console.LarpTools.Command.PullReady qualified as PullReady
import Console.LarpTools.Command.Release qualified as Release
import Console.LarpTools.Command.ReviewDismiss qualified as ReviewDismiss
import Console.LarpTools.Command.ReviewPost qualified as ReviewPost
import Console.LarpTools.Command.ReviewRequest qualified as ReviewRequest
import Console.LarpTools.Command.ShaderInfo qualified as ShaderInfo
import Console.LarpTools.Command.Watch qualified as Watch
import Console.LarpTools.Exit (usageError)
import LarpTools.Cli (parseArgs)
import LarpTools.Cli.Types (Command (..), Invocation (..), Parsed (..))


-- | Run the tool with the process's arguments.
run :: IO ()
run =
    getArgs >>= \args -> case parseArgs args of
        Left usage -> usageError $ T.pack usage
        Right (ShowText text) -> putStr text
        Right (Run invocation) -> dispatch invocation


-- | Each command to its runner.
dispatch :: Invocation -> IO ()
dispatch Invocation {common, command} = case command of
    Doctor scope -> Doctor.run common scope
    Watch options -> Watch.run common options
    ReviewPost options -> ReviewPost.run common options
    FetchBase options -> FetchBase.run common options
    Release action options -> Release.run common action options
    PullOpen options -> PullOpen.run common options
    PullReady options -> PullReady.run common options
    CommentPost options -> Comment.run common options
    ReviewRequest options -> ReviewRequest.run common options
    ReviewDismiss options -> ReviewDismiss.run common options
    Publish options -> Publish.run common options
    Package action -> Package.run common action
    LogRemoval options -> LogRemoval.run common options
    ShaderInfo options -> ShaderInfo.run common options
    Mutate options -> Mutate.run common options
