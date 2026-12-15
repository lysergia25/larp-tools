{- | @larp-tools watch@: one check, or checks every so many seconds until
one is news. Each check loads the state, runs, and saves the state the
check decided on; a failed check leaves it as it was. While waiting, a
check that could not reach the host is tried again after a backoff, each
retry said on stderr.
-}
module Console.LarpTools.Command.Watch
    ( run
    ) where

import Control.Concurrent (threadDelay)
import Data.Time (getCurrentTime)
import Numeric.Natural (Natural)
import System.IO (stderr)

import Data.Text qualified as T
import Data.Text.IO qualified as T

import Console.LarpTools.Exit (failCommand)
import Console.LarpTools.Print (putStyled)
import Console.LarpTools.Setup (HostRun (..), forHost, requireInput)
import Console.LarpTools.Stack (readClient, runForge)
import LarpTools.Cli.Types (Common, WatchOptions (..), WatchWait (..))
import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Forge.Types (Login (..), Owner (..), RepoRef (..))
import LarpTools.Input (InputFile (..), readInputText)
import LarpTools.Watch
    ( Checked (..)
    , Waiting (..)
    , WatchError (..)
    , WatchInput (..)
    , describeWatchError
    , parseWatchlist
    , renderWatch
    , retryDelay
    , transientWatchError
    , waitForNews
    , watchExitCode
    , watchOnce
    )
import LarpTools.Watch.State (loadState, saveState, stateFilePath)


-- | Sleep so many seconds.
sleep :: Natural -> IO ()
sleep secs = threadDelay $ fromIntegral secs * 1_000_000


-- | Run @watch@ on the selected host.
run :: Common -> WatchOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    watchlist <- case options.watchlistFile of
        Nothing -> pure []
        Just path -> parseWatchlist <$> requireInput "watch" (readInputText InputFile {what = "the watchlist", flag = "--watchlist", path})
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
                Right state -> runForge setting.verbosity host client $ watchOnce input state
        keep state = either (Left . WatchStateUnwritable) Right <$> saveState statePath state
    result <- case options.wait of
        Nothing ->
            check >>= \case
                Left failure -> pure $ Left failure
                Right checked -> (checked.report <$) <$> keep checked.printed
        Just WatchWait {seconds = secs, wake} ->
            waitForNews
                wake
                Waiting
                    { keep
                    , pause = sleep secs
                    , transient = transientWatchError
                    , beforeRetry = \n failure -> do
                        let delay = retryDelay secs n
                        T.hPutStrLn stderr $
                            "larp-tools: watch: "
                                <> describeWatchError failure
                                <> "; trying again in "
                                <> T.pack (show delay)
                                <> " s (retry "
                                <> T.pack (show n)
                                <> ")"
                        sleep delay
                    }
                check
    case result of
        Left failure -> failCommand "watch" (describeWatchError failure) (watchExitCode failure)
        Right report -> putStyled common $ renderWatch report
