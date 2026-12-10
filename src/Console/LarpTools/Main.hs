{- | The executable: parse the command line, load the config and the token,
build the real interpreters, run the command, and turn its result into
output and an exit code.
-}
module Console.LarpTools.Main
    ( run
    ) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (UTCTime (..), getCurrentTime)
import Data.Traversable (for)
import Effectful (runEff)
import System.Directory (getModificationTime)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Cli
    ( Command (..)
    , DoctorScope (..)
    , Invocation (..)
    , Parsed (..)
    , ReviewPostOptions (..)
    , WatchOptions (..)
    , parseArgs
    )
import LarpTools.Config
    ( Config (..)
    , HostConfig (..)
    , Repos (..)
    , ReviewConfig (..)
    , defaultConfigPath
    , describeConfigError
    , hostList
    , loadConfig
    , selectHost
    , spacingSeconds
    )
import LarpTools.Config.Token (Token, readToken)
import LarpTools.Doctor (DoctorInput (..), DoctorReport, TokenStatus (..), doctor, doctorPassed, renderDoctor)
import LarpTools.Forge.Effect.Issues (runIssuesHttp)
import LarpTools.Forge.Effect.Pulls (runPullsHttp)
import LarpTools.Forge.Effect.ReviewWrites (runReviewWritesHttp, runReviewWritesRefused)
import LarpTools.Forge.Effect.Reviews (runReviewsHttp)
import LarpTools.Forge.Effect.Server (runServerHttp)
import LarpTools.Forge.Effect.Timeline (runTimelineHttp)
import LarpTools.Forge.Http (Client, ClientSettings (..), newClient, systemClock)
import LarpTools.Forge.Http.Retry (defaultRetryPolicy)
import LarpTools.Forge.Types (HostId (..), Login (..), Owner (..), RepoRef (..))
import LarpTools.Git (runGitProcess)
import LarpTools.Log (runLogStderr)
import LarpTools.Review.Comments (parseComments)
import LarpTools.Review.Post (PostInput (..), describePostReviewError, postExitCode, postReview, renderOutcome, usableBody)
import LarpTools.Review.Privacy (withoutTerm)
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


-- | Run the tool with the process's arguments. Exit codes: 0 done and every
-- check passed, 1 a check failed (doctor) or the command failed (watch),
-- 2 a usage or config error.
run :: IO ()
run =
    getArgs >>= \args -> case parseArgs args of
        Left usage -> failWith $ T.pack usage
        Right (ShowText text) -> putStr text
        Right (Run invocation) -> runInvocation invocation


runInvocation :: Invocation -> IO ()
runInvocation invocation = do
    path <- maybe defaultConfigPath pure invocation.configFile
    config <- loadConfig path >>= either (failWith . describeConfigError) pure
    selected <- either (failWith . describeConfigError) pure $ selectHost invocation.selectedHost config.hosts
    case invocation.command of
        Doctor scope -> do
            let hosts = case scope of
                    SelectedHost -> selected :| []
                    AllHosts -> hostList config.hosts
                several = length hosts > 1
            passed <- for hosts $ \host -> do
                when several $ T.putStrLn $ "== " <> host.hostId.unHostId
                report <- doctorHost invocation path host
                T.putStr $ renderDoctor report
                pure $ doctorPassed report
            exitWith $ if and passed then ExitSuccess else ExitFailure 1
        Watch options -> watchHost invocation options selected
        ReviewPost options -> reviewHost invocation options config selected


-- | Run @review post@ on a host: read the files, then the command. A dry
-- run gets a write interpreter that sends nothing.
reviewHost :: Invocation -> ReviewPostOptions -> Config -> HostConfig -> IO ()
reviewHost invocation options config host = do
    review <- maybe (failWith "review post: the config has no [review] privacy-terms") pure config.review
    terms <-
        either (failWith . ("review post: " <>)) pure $
            maybe Right withoutTerm options.allow $
                toList review.privacyTerms
    body <-
        try (T.readFile options.bodyFile) >>= \case
            Right text -> maybe (failWith $ "review post: the body file is empty: " <> T.pack options.bodyFile) pure $ usableBody text
            Left (e :: IOException) -> failWith $ "review post: " <> T.pack (show e)
    written <- floorSeconds <$> getModificationTime options.bodyFile
    comments <- case options.commentsFile of
        Nothing -> pure []
        Just file ->
            try (LBS.readFile file) >>= \case
                Left (e :: IOException) -> failWith $ "review post: bad comments file: " <> T.pack (show e)
                Right raw -> either (failWith . ("review post: bad comments file: " <>)) (pure . toList) $ parseComments raw
    found <- readToken host.tokenEnv host.tokenFrom
    client <- clientFor host $ fst <$> either (const Nothing) Just found
    let input =
            PostInput
                { repo = host.repos.upstream
                , number = options.number
                , event = options.event
                , expectedHead = options.expectedHead
                , body
                , bodyWrittenAt = written
                , comments
                , seenAfter = options.seenAfter
                , terms
                , dryRun = options.dryRun
                }
        writes
            | options.dryRun = runReviewWritesRefused
            | otherwise = runReviewWritesHttp client
    result <-
        runEff
            . runLogStderr invocation.verbosity
            . runServerHttp client
            . runPullsHttp client
            . runIssuesHttp client
            . runReviewsHttp client
            . writes
            $ postReview input
    case result of
        Left failure -> do
            T.hPutStr stderr $ T.unlines $ map ("larp-tools: review post: " <>) $ T.lines $ describePostReviewError failure
            exitWith $ ExitFailure $ postExitCode failure
        Right outcome -> T.putStr $ renderOutcome outcome
  where
    floorSeconds t = t {utctDayTime = fromInteger $ floor $ utctDayTime t}


-- | Run @watch@ on a host: one check, or checks every so many seconds
-- until one is news. Each check loads the state, runs, and saves the
-- state; a failed check leaves it as it was.
watchHost :: Invocation -> WatchOptions -> HostConfig -> IO ()
watchHost invocation options host = do
    watchlist <- case options.watchlistFile of
        Nothing -> pure []
        Just file ->
            try (T.readFile file) >>= \case
                Left (e :: IOException) -> failWith $ "watch: --watchlist: " <> T.pack (show e)
                Right text -> pure $ parseWatchlist text
    found <- readToken host.tokenEnv host.tokenFrom
    client <- clientFor host $ fst <$> either (const Nothing) Just found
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
                    runEff
                        ( runLogStderr invocation.verbosity
                            . runServerHttp client
                            . runPullsHttp client
                            . runIssuesHttp client
                            . runTimelineHttp client
                            . runReviewsHttp client
                            $ watchOnce input state
                        )
                        >>= \case
                            Left failure -> pure $ Left failure
                            Right (report, state') ->
                                either (Left . WatchStateUnwritable) (const $ Right report)
                                    <$> saveState statePath state'
    result <- case options.waitSeconds of
        Nothing -> check
        Just secs -> waitForNews (threadDelay $ fromIntegral secs * 1_000_000) check
    case result of
        Left failure -> do
            T.hPutStrLn stderr $ "larp-tools: watch: " <> describeWatchError failure
            exitWith $ ExitFailure $ watchExitCode failure
        Right report -> T.putStr $ renderWatch report


-- | Run the doctor's checks on one host, with that host's token.
doctorHost :: Invocation -> FilePath -> HostConfig -> IO DoctorReport
doctorHost invocation path host = do
    found <- readToken host.tokenEnv host.tokenFrom
    client <- clientFor host $ fst <$> either (const Nothing) Just found
    let input =
            DoctorInput
                { configPath = path
                , host
                , token = either TokenMissing (TokenFound . snd) found
                }
    runEff
        . runLogStderr invocation.verbosity
        . runGitProcess [host.tokenEnv]
        . runServerHttp client
        $ doctor input


-- | A real client for a host.
clientFor :: HostConfig -> Maybe Token -> IO Client
clientFor host token =
    newClient
        ClientSettings
            { hostId = host.hostId
            , baseUrl = host.baseUrl
            , userAgent = host.userAgent
            , token
            , spacing = spacingSeconds host.spacing
            , clock = systemClock
            , retryPolicy = defaultRetryPolicy
            }


-- | Print a usage or config error and exit 2.
failWith :: Text -> IO a
failWith message = do
    T.hPutStrLn stderr $ "larp-tools: " <> message
    exitWith $ ExitFailure 2
