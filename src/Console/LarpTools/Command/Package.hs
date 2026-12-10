{- | @larp-tools package list|rm@ on the selected host: the test builds in
its fork owner's package registry. @list@ reads with the token if there
is one (the quota needs it); @rm@ needs it unless the run is dry.
-}
module Console.LarpTools.Command.Package
    ( run
    ) where

import Data.Text qualified as T
import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand)
import Console.LarpTools.Setup (HostRun (..), forHost)
import Console.LarpTools.Stack (readClient, runForge, writeClient)
import LarpTools.Cli.Types (Common, PackageAction (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Effect.PackageWrites (runPackageWritesHttp, runPackageWritesRefused)
import LarpTools.Forge.Error (describeApiFailure)
import LarpTools.Forge.Types (RepoRef (..))
import LarpTools.TestBuilds (describeRemoveError, listTestBuilds, removeExitCode, removeTestBuild, renderListing)


-- | Run a @package@ command on the selected host.
run :: Common -> PackageAction -> IO ()
run common action = do
    setting <- forHost common
    let host = setting.host
        owner = host.repos.fork.owner
    case action of
        PackageList -> do
            client <- readClient host
            result <- runForge setting.verbosity host client $ listTestBuilds owner
            case result of
                Left failure -> failCommand "package list" (describeApiFailure failure) 1
                Right listing -> T.putStr $ T.unlines $ renderListing listing
        PackageRemove version dryRun -> do
            client <- writeClient "package rm" dryRun host
            let writes = if dryRun then runPackageWritesRefused else runPackageWritesHttp client
            result <- runForge setting.verbosity host client $ writes $ removeTestBuild owner version dryRun
            case result of
                Left failure -> failCommand "package rm" (describeRemoveError failure) (removeExitCode failure)
                Right done -> T.putStrLn done
