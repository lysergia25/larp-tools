{- | @larp-tools fetch-base@: download and verify upstream's official zips
of a release; one line per verified zip.
-}
module Console.LarpTools.Command.FetchBase
    ( run
    ) where

import Control.Monad (when)
import Data.Foldable (for_, toList)

import Data.Text qualified as T
import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommandOnce, usageError)
import Console.LarpTools.Setup (HostRun (..), forHost, loadReleaseSpec)
import Console.LarpTools.Stack (readClient, runForge)
import LarpTools.Cli.Types (Common, FetchBaseOptions (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Types (HostId (..), renderRepoRef)
import LarpTools.Release.FetchBase (FetchInput (..), describeFetchBaseError, fetchBase, fetchExitCode, renderFetched)


-- | Run @fetch-base@ on the selected host's upstream.
run :: Common -> FetchBaseOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    for_ options.upstreamGuard $ \wanted ->
        when (wanted /= host.repos.upstream) $
            usageError $
                "fetch-base: host "
                    <> host.hostId.unHostId
                    <> "'s upstream is "
                    <> renderRepoRef host.repos.upstream
                    <> ", not "
                    <> renderRepoRef wanted
    spec <- loadReleaseSpec "fetch-base: "
    client <- readClient host
    let input =
            FetchInput
                { repo = host.repos.upstream
                , tag = options.tag
                , into = options.into
                , kinds = options.kinds
                , spec
                }
    result <- runForge setting.verbosity host client $ fetchBase input
    case result of
        Left failure -> failCommandOnce "fetch-base" (describeFetchBaseError failure) (fetchExitCode failure)
        Right fetched -> T.putStr $ T.unlines $ map renderFetched $ toList fetched
