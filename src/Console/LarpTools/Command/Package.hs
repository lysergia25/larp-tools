{- | @larp-tools package list|rm@ on the selected host: the test builds
where it keeps them (its fork owner's package registry on Forgejo, its
fork's pre-releases on GitHub). @list@ reads with the token if there is
one (the quota needs it); @rm@ needs it unless the run is dry, and a dry
run sends no write.
-}
module Console.LarpTools.Command.Package
    ( run
    ) where

import Effectful (Eff, IOE, (:>))

import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand)
import Console.LarpTools.Print (putStyled)
import Console.LarpTools.Setup (HostRun (..), forHost)
import Console.LarpTools.Stack (readClient, runForge, writeClient)
import LarpTools.Cli.Types (Common, PackageAction (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Effect.PackageWrites (PackageWrites, runPackageWritesHttp, runPackageWritesRefused)
import LarpTools.Forge.Effect.RefWrites (RefWrites, runRefWritesHttp, runRefWritesRefused)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites, runReleaseWritesHttp, runReleaseWritesRefused)
import LarpTools.Forge.Error (describeApiFailure)
import LarpTools.Log (Log)
import LarpTools.Styled (styledLines)
import LarpTools.TestBuilds (describeRemoveError, listTestBuilds, removeExitCode, removeTestBuild, renderListing)
import LarpTools.TestStore (TestStore (..))


-- | Run a @package@ command on the selected host.
run :: Common -> PackageAction -> IO ()
run common action = do
    setting <- forHost common
    let host = setting.host
        store = TestStore {forge = host.forge, baseUrl = host.baseUrl, fork = host.repos.fork}
    case action of
        PackageList -> do
            client <- readClient host
            result <- runForge setting.verbosity host client $ listTestBuilds store
            case result of
                Left failure -> failCommand "package list" (describeApiFailure failure) 1
                Right listing -> putStyled common $ styledLines $ renderListing listing
        PackageRemove version dryRun -> do
            client <- writeClient "package rm" dryRun host
            let writes :: (IOE :> es, Log :> es) => Eff (RefWrites : ReleaseWrites : PackageWrites : es) a -> Eff es a
                writes
                    | dryRun = runPackageWritesRefused . runReleaseWritesRefused . runRefWritesRefused
                    | otherwise = runPackageWritesHttp client . runReleaseWritesHttp client . runRefWritesHttp client
            result <- runForge setting.verbosity host client $ writes $ removeTestBuild store version dryRun
            case result of
                Left failure -> failCommand "package rm" (describeRemoveError failure) (removeExitCode failure)
                Right done -> T.putStrLn done
