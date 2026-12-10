{- | @larp-tools watch@: one check, or checks every so many seconds until
one is news. Each check loads the state, runs, and saves the state; a
failed check leaves it as it was.
-}
module Console.LarpTools.Command.Watch
    ( run
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Data.Time (getCurrentTime)

import Data.Text qualified as T
import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommandOnce, usageError)
import Console.LarpTools.Setup (HostRun (..), forHost)
import Console.LarpTools.Stack (readClient, runForge)
import LarpTools.Cli.Types (Common, WatchOptions (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Types (Login (..), Owner (..), RepoRef (..))
import LarpTools.Watch
    ( WatchError (..)
    , WatchInput (..)
    , describeWatchError
    , parseWatchlist
    , renderWatch
    , waitForNews
    , watchExitCode
    , watchOnce
    )
import LarpTools.Watch.State (loadState, saveState, stateFilePath)


-- | Run @watch@ on the selected host.
run :: Common -> WatchOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    watchlist <- case options.watchlistFile of
        Nothing -> pure []
        Just file ->
            try (T.readFile file) >>= \case
                Left (e :: IOException) -> usageError $ "watch: --watchlist: " <> T.pack (show e)
                Right text -> pure $ parseWatchlist text
    client <- readClient host
    statePath <- stateFilePath host.hostId
    let check = do
            now <- getCurrentTime
            let input =
                    WatchInput
                        { repo = host.repos.upstream
                        , owner = Login host.repos.fork.owner.unOwner
                        , watchlist
                        , extra = options.extra
                        , now
                        , sinceOverride = options.sinceTime
                        }
            loadState statePath >>= \case
                Left why -> pure $ Left $ WatchStateUnreadable why
                Right state ->
                    runForge setting.verbosity host client (watchOnce input state) >>= \case
                        Left failure -> pure $ Left failure
                        Right (report, state') ->
                            either (Left . WatchStateUnwritable) (const $ Right report)
                                <$> saveState statePath state'
    result <- case options.waitSeconds of
        Nothing -> check
        Just secs -> waitForNews (threadDelay $ fromIntegral secs * 1_000_000) check
    case result of
        Left failure -> failCommandOnce "watch" (describeWatchError failure) (watchExitCode failure)
        Right report -> T.putStr $ renderWatch report
