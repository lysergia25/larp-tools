{- | The executable: parse the command line, load the config and the token,
build the real interpreters, run the command, and turn its result into
output and an exit code.
-}
module Console.LarpTools.Main
    ( run
    ) where

import Control.Applicative ((<|>))
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, finally, try)
import Control.Monad (unless, when)
import Data.Foldable (for_, toList)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (UTCTime (..), getCurrentTime)
import Data.Traversable (for)
import Data.Version (showVersion)
import Effectful (Eff, IOE, runEff, (:>))
import Paths_larp_tools (getDataFileName, version)
import System.Directory
    ( XdgDirectory (XdgCache)
    , canonicalizePath
    , createDirectory
    , getCurrentDirectory
    , getModificationTime
    , getTemporaryDirectory
    , getXdgDirectory
    , makeAbsolute
    , removePathForcibly
    )
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (stderr)
import System.Posix.Process (getProcessID)

import Data.Aeson.Encode.Pretty (encodePretty)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as T

import LarpTools.Archive (runArchiveProcess)
import LarpTools.Cli (parseArgs)
import LarpTools.Cli.Types
    ( Command (..)
    , CommentOptions (..)
    , Common (..)
    , DoctorScope (..)
    , FetchBaseOptions (..)
    , Invocation (..)
    , LogRemovalOptions (..)
    , MutateOptions (..)
    , Parsed (..)
    , PublishOptions (..)
    , PullOpenOptions (..)
    , PullReadyOptions (..)
    , ReleaseAction (..)
    , ReleaseOptions (..)
    , ReviewDismissOptions (..)
    , ReviewPostOptions (..)
    , ReviewRequestOptions (..)
    , ShaderInfoOptions (..)
    , WatchOptions (..)
    )
import LarpTools.Comment (CommentInput (..), commentExitCode, describeCommentError, postComment, renderCommentOutcome)
import LarpTools.Config
    ( Config (..)
    , ConfigError (..)
    , CpuConfig (..)
    , HostConfig (..)
    , PublishConfig (..)
    , Repos (..)
    , ReviewConfig (..)
    , ShaderConfig (..)
    , defaultConfigPath
    , describeConfigError
    , hostList
    , loadConfig
    , selectHost
    , spacingSeconds
    )
import LarpTools.Config.Token (Token, describeTokenError, gitAuth, readToken)
import LarpTools.Cpu (runMachineIO)
import LarpTools.Cpu.CoreChoice (CoreChoice (..))
import LarpTools.Doctor (DoctorInput (..), DoctorReport, TokenStatus (..), doctor, doctorPassed, renderDoctor)
import LarpTools.Files (Files, runFilesIO)
import LarpTools.Forge.Effect.CommentWrites (runCommentWritesHttp, runCommentWritesRefused)
import LarpTools.Forge.Effect.Downloads (Downloads, runDownloadsHttp)
import LarpTools.Forge.Effect.Issues (runIssuesHttp)
import LarpTools.Forge.Effect.PullWrites (runPullWritesHttp, runPullWritesRefused)
import LarpTools.Forge.Effect.Pulls (runPullsHttp)
import LarpTools.Forge.Effect.Refs (Refs, runRefsHttp)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites, runReleaseWritesHttp, runReleaseWritesRefused)
import LarpTools.Forge.Effect.Releases (Releases, runReleasesHttp)
import LarpTools.Forge.Effect.ReviewWrites (runReviewWritesHttp, runReviewWritesRefused)
import LarpTools.Forge.Effect.ReviewerWrites (runReviewerWritesHttp, runReviewerWritesRefused)
import LarpTools.Forge.Effect.Reviews (runReviewsHttp)
import LarpTools.Forge.Effect.Server (runServerHttp)
import LarpTools.Forge.Effect.Timeline (runTimelineHttp)
import LarpTools.Forge.Http (Client, ClientSettings (..), newClient, systemClock)
import LarpTools.Forge.Http.Retry (defaultRetryPolicy)
import LarpTools.Forge.Types (HostId (..), Login (..), Owner (..), RepoRef (..), renderBaseUrl, renderRepoRef)
import LarpTools.Git (Git, runGitProcess)
import LarpTools.Log (Log, runLogStderr)
import LarpTools.Mutate (MutateInput (..), describeMutateError, mutate, mutateErrorExitCode)
import LarpTools.Mutate.Plan (parsePlan, planFolder)
import LarpTools.Mutate.Render (mutateOutcomeJson, renderMutateOutcome)
import LarpTools.Mutate.Verdict (outcomeExitCode)
import LarpTools.Mutate.Work (runWorkIO)
import LarpTools.PlayLog (RemovalInput (..), describeLogRemovalError, findRemovals, removalExitCode, removalsJson)
import LarpTools.PlayLog.Render (renderRemovals)
import LarpTools.Pool (runPoolIO)
import LarpTools.Publish (PublishFlags (..), PublishInput (..), PublishSettings (..), describePublishError, publishExitCode, runPublish)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Pull.Open
    ( OpenInput (..)
    , ReadyInput (..)
    , describePullError
    , openPull
    , pullExitCode
    , readyPull
    )
import LarpTools.Pull.Open qualified as Pull
import LarpTools.Release.FetchBase (FetchInput (..), describeFetchBaseError, fetchBase, fetchExitCode, renderFetched)
import LarpTools.Release.Publish
    ( CreateInput (..)
    , UpdateInput (..)
    , Wanted (..)
    , describeReleaseError
    , releaseCreate
    , releaseExitCode
    , releaseUpdate
    , releaseVerify
    , renderReleaseOutcome
    )
import LarpTools.Release.Spec (ReleaseSpec (..), defaultSpecPath, loadSpec)
import LarpTools.Repo (Pushes (..), runRepoProcess, runRepoWritesProcess)
import LarpTools.Review.Comments (parseComments)
import LarpTools.Review.Dismiss (DismissInput (..), describeDismissError, dismiss, dismissExitCode, renderDismissOutcome)
import LarpTools.Review.Post (PostInput (..), describePostReviewError, postExitCode, postReview, renderOutcome, usableBody)
import LarpTools.Review.Privacy (Term, withoutTerm)
import LarpTools.Review.Request (RequestInput (..), describeRequestError, renderRequestOutcome, requestExitCode, requestReview)
import LarpTools.Shader.Adapter (AdapterSetup (..), runShaderAdapterIO)
import LarpTools.Shader.Info (InfoInput (..), describeInfoError, infoErrorExitCode, reportExitCode, shaderInfo)
import LarpTools.Shader.Render (infoJson, renderInfo)
import LarpTools.Shader.Settings (resolveSettings)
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
-- check passed, 1 a check failed (doctor) or the command failed, 2 a usage
-- or config error; @review post@, @fetch-base@ and @release@ have more
-- (their modules' exit-code functions).
run :: IO ()
run =
    getArgs >>= \args -> case parseArgs args of
        Left usage -> failWith $ T.pack usage
        Right (ShowText text) -> putStr text
        Right (Run invocation) -> runInvocation invocation


runInvocation :: Invocation -> IO ()
runInvocation invocation = case invocation.command of
    LogRemoval options -> logRemoval options
    ShaderInfo options -> shaderInfoMain invocation options
    Mutate options -> mutateMain invocation options
    _ -> runWithConfig invocation


-- | Run @shader info@: the config is optional (its @[shader]@ and @[cpu]@
-- tables give defaults), no host is used.
shaderInfoMain :: Invocation -> ShaderInfoOptions -> IO ()
shaderInfoMain invocation options = do
    config <- optionalConfig invocation
    let shaderTable = config >>= (.shader)
        cpuTable = config >>= (.cpu)
    shaders <-
        maybe (failWith "shader info: give --shaders FILE, or file in the config's [shader] table") pure $
            options.shaders <|> (shaderTable >>= (.shaderFile))
    checkout <- maybe getCurrentDirectory pure $ options.repo <|> (shaderTable >>= (.shaderCheckout))
    cacheDir <- getXdgDirectory XdgCache "larp-tools"
    let input =
            InfoInput
                { revision = fromMaybe "HEAD" options.rev
                , base = options.base
                , selection = options.selection
                , settings = resolveSettings options.settings
                , cores = fromMaybe AutoCores $ options.cores <|> ((.defaultCores) <$> cpuTable)
                , shaders
                }
        setup = AdapterSetup {checkout, cacheDir, installed = getDataFileName}
    result <- runEff . runMachineIO (cpuTable >>= (.gameRunning)) . runShaderAdapterIO setup $ shaderInfo input
    case result of
        Left failure -> do
            T.hPutStrLn stderr $ "larp-tools: shader info: " <> describeInfoError failure
            exitWith $ ExitFailure $ infoErrorExitCode failure
        Right report -> do
            if options.json
                then LBC.putStrLn $ encodePretty $ infoJson report
                else T.putStr $ renderInfo report
            case reportExitCode report of
                0 -> pure ()
                code -> exitWith $ ExitFailure code


-- | The config, for the commands that need none: @--config@'s (which
-- must load), else the default file if there is one.
optionalConfig :: Invocation -> IO (Maybe Config)
optionalConfig invocation = case invocation.common.configFile of
    Just path -> Just <$> (loadConfig path >>= either (failWith . describeConfigError) pure)
    Nothing ->
        defaultConfigPath >>= loadConfig >>= \case
            Left (ConfigMissing _) -> pure Nothing
            Left failure -> failWith $ describeConfigError failure
            Right c -> pure $ Just c


-- | Run @mutate@: the plan, the run's own folder (removed afterwards
-- unless @--keep@), the real copies, processes and threads.
mutateMain :: Invocation -> MutateOptions -> IO ()
mutateMain invocation options = do
    config <- optionalConfig invocation
    let cpuTable = config >>= (.cpu)
    planPath <- makeAbsolute options.planFile
    planText <-
        try (BS.readFile planPath) >>= \case
            Left (e :: IOException) -> failWith $ "mutate: cannot read the plan " <> T.pack planPath <> ": " <> T.pack (show e)
            Right bytes -> either (const $ failWith $ "mutate: the plan " <> T.pack planPath <> " is not UTF-8 text") pure $ TE.decodeUtf8' bytes
    plan <- case parsePlan planText of
        Left problems -> failWith $ T.intercalate "\n" $ ("mutate: the plan " <> T.pack planPath <> " is refused:") : map ("  " <>) problems
        Right p -> pure p
    folder <- canonicalizePath $ planFolder planPath plan
    work <- newWorkFolder
    let input =
            MutateInput
                { plan
                , folder
                , cores = fromMaybe AutoCores $ options.cores <|> ((.defaultCores) <$> cpuTable)
                , jobs = options.jobs
                , timeout = options.timeout
                , keep = options.keep
                , work
                }
    result <-
        (runEff . runMachineIO (cpuTable >>= (.gameRunning)) . runWorkIO work (T.hPutStrLn stderr) . runPoolIO $ mutate input)
            `finally` unless options.keep (removePathForcibly work)
    case result of
        Left failure -> do
            T.hPutStrLn stderr $ "larp-tools: mutate: " <> describeMutateError failure
            exitWith $ ExitFailure $ mutateErrorExitCode failure
        Right outcome -> do
            if options.json
                then LBC.putStrLn $ encodePretty $ mutateOutcomeJson outcome
                else T.putStr $ renderMutateOutcome outcome
            case outcomeExitCode outcome of
                0 -> pure ()
                code -> exitWith $ ExitFailure code


-- | A new folder of the run's own under the temporary folder
-- (@$TMPDIR@).
newWorkFolder :: IO FilePath
newWorkFolder = do
    tmp <- getTemporaryDirectory
    pid <- getProcessID
    now <- getCurrentTime
    let folder = tmp </> ("larp-tools-mutate-" <> show pid <> "-" <> show (floor (utctDayTime now) :: Integer))
    createDirectory folder
    pure folder


-- | Run @log removal@: it reads the log and nothing else.
logRemoval :: LogRemovalOptions -> IO ()
logRemoval options = do
    result <- runEff . runFilesIO $ findRemovals RemovalInput {playLog = options.playLog, before = fromIntegral options.beforeSeconds}
    case result of
        Left failure -> do
            T.hPutStrLn stderr $ "larp-tools: log removal: " <> describeLogRemovalError failure
            exitWith $ ExitFailure $ removalExitCode failure
        Right removals
            | options.json -> LBC.putStrLn $ encodePretty $ removalsJson options.playLog removals
            | otherwise -> T.putStr $ renderRemovals $ toList removals


runWithConfig :: Invocation -> IO ()
runWithConfig invocation = do
    path <- maybe defaultConfigPath pure invocation.common.configFile
    config <- loadConfig path >>= either (failWith . describeConfigError) pure
    selected <- either (failWith . describeConfigError) pure $ selectHost invocation.common.selectedHost config.hosts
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
        FetchBase options -> fetchBaseHost invocation options selected
        Release action options -> releaseHost invocation action options selected
        PullOpen options -> pullOpenHost invocation options config selected
        PullReady options -> pullReadyHost invocation options selected
        CommentPost options -> commentHost invocation options config selected
        ReviewRequest options -> reviewRequestHost invocation options selected
        ReviewDismiss options -> reviewDismissHost invocation options config selected
        Publish options -> publishHost invocation options config selected
        LogRemoval options -> logRemoval options
        ShaderInfo options -> shaderInfoMain invocation options
        Mutate options -> mutateMain invocation options


-- | Run @fetch-base@ on a host: the spec, then the command; one line per
-- verified zip.
fetchBaseHost :: Invocation -> FetchBaseOptions -> HostConfig -> IO ()
fetchBaseHost invocation options host = do
    for_ options.upstreamGuard $ \wanted ->
        when (wanted /= host.repos.upstream) $
            failWith $
                "fetch-base: host "
                    <> host.hostId.unHostId
                    <> "'s upstream is "
                    <> renderRepoRef host.repos.upstream
                    <> ", not "
                    <> renderRepoRef wanted
    spec <- defaultSpecPath >>= loadSpec >>= either (failWith . ("fetch-base: the release spec: " <>)) pure
    found <- readToken host.tokenEnv host.tokenFrom
    client <- clientFor host $ fst <$> either (const Nothing) Just found
    let input =
            FetchInput
                { repo = host.repos.upstream
                , tag = options.tag
                , into = options.into
                , kinds = options.kinds
                , spec
                }
    result <-
        runEff
            . runLogStderr invocation.common.verbosity
            . runFilesIO
            . runDownloadsHttp client
            . runReleasesHttp client
            $ fetchBase input
    case result of
        Left failure -> do
            T.hPutStrLn stderr $ "larp-tools: fetch-base: " <> describeFetchBaseError failure
            exitWith $ ExitFailure $ fetchExitCode failure
        Right fetched -> T.putStr $ T.unlines $ map renderFetched $ toList fetched


-- | Run a @release@ command on a host's fork. @create@ and @update@ need
-- the token; @verify@ runs without the write effect, so it cannot write.
releaseHost :: Invocation -> ReleaseAction -> ReleaseOptions -> HostConfig -> IO ()
releaseHost invocation action options host = do
    let fork = host.repos.fork
        name = case action of
            CreateAction _ -> "create"
            UpdateAction {} -> "update"
            VerifyAction -> "verify"
        prefix = "release " <> name <> ": "
    for_ options.forkGuard $ \wanted ->
        when (wanted /= fork) $
            failWith $
                prefix <> "host " <> host.hostId.unHostId <> "'s fork is " <> renderRepoRef fork <> ", not " <> renderRepoRef wanted
    body <-
        try (BS.readFile options.bodyFile) >>= \case
            Left (e :: IOException) -> failWith $ prefix <> T.pack (show e)
            Right raw -> either (const $ failWith $ prefix <> "the body file is not UTF-8") pure $ TE.decodeUtf8' raw
    found <- readToken host.tokenEnv host.tokenFrom
    token <- case (found, action) of
        (Right (t, _), _) -> pure $ Just t
        (Left _, VerifyAction) -> pure Nothing
        (Left errs, _) -> failWith $ prefix <> "no token: " <> T.intercalate "; " (map describeTokenError $ toList errs)
    client <- clientFor host token
    let wanted =
            Wanted
                { fork
                , author = host.gitUser
                , tag = options.tag
                , title = options.title
                , body
                , zipFile = options.zipFile
                , commit = options.commit
                }
        reads' :: Eff '[Git, Files, Downloads, Refs, Releases, Log, IOE] a -> IO a
        reads' =
            runEff
                . runLogStderr invocation.common.verbosity
                . runReleasesHttp client
                . runRefsHttp client
                . runDownloadsHttp client
                . runFilesIO
                . runGitProcess [host.tokenEnv]
    result <- case action of
        CreateAction branch -> reads' $ runReleaseWritesHttp client $ releaseCreate CreateInput {wanted, branch}
        UpdateAction branch repoDir expectedId -> do
            spec <- defaultSpecPath >>= loadSpec >>= either (failWith . (prefix <>) . ("the release spec: " <>)) pure
            reads' $
                runReleaseWritesHttp client $
                    releaseUpdate UpdateInput {wanted, branch, repoDir, inputsDir = spec.inputsDir, expectedId}
        VerifyAction -> reads' $ releaseVerify wanted
    case result of
        Left failure -> do
            T.hPutStrLn stderr $ "larp-tools: " <> prefix <> describeReleaseError fork options.tag failure
            exitWith $ ExitFailure $ releaseExitCode failure
        Right outcome -> T.putStrLn $ renderReleaseOutcome host.baseUrl fork outcome


-- | Run @publish@ on a host: the settings from the config's @[publish]@
-- table, the host and the flags; then the step. A dry run cannot push or
-- write a release (both write interpreters refuse).
publishHost :: Invocation -> PublishOptions -> Config -> HostConfig -> IO ()
publishHost invocation options config host = do
    pc <- maybe (failWith "publish: the config has no [publish] table (see config.example.toml)") pure config.publish
    remote <- maybe (failWith $ "publish: host " <> host.hostId.unHostId <> " has no fork-remote (the local checkout's git remote of its fork)") pure host.forkRemote
    spec <- defaultSpecPath >>= loadSpec >>= either (failWith . ("publish: the release spec: " <>)) pure
    cwd <- getCurrentDirectory
    out <- case options.out <|> pc.out of
        Just dir -> pure $ cwd </> dir
        Nothing -> failWith "publish: give --out DIR or [publish] out"
    found <- readToken host.tokenEnv host.tokenFrom
    let token = either (const Nothing) (Just . fst) found
        web = T.dropWhileEnd (== '/') $ renderBaseUrl host.baseUrl
        settings =
            PublishSettings
                { site = Site {web, upstream = host.repos.upstream, fork = host.repos.fork, shift = host.numberShift}
                , baseUrl = host.baseUrl
                , hostId = host.hostId
                , agent = host.userAgent
                , gitUser = host.gitUser
                , forkRemote = remote
                , pushAuth = gitAuth web host.gitUser.unLogin <$> token
                , repo = pc.checkout
                , out
                , listFile = maybe pc.playList (cwd </>) options.list
                , templateFile = pc.installTemplate
                , switchesFile = pc.switches
                , playDir = (cwd </>) <$> (options.play <|> pc.playedInstall)
                , playBranch = pc.playBranch
                , owner = pc.branchOwner
                , terms = pc.publicTextTerms
                , baseZip = (cwd </>) <$> options.baseZip
                , toolVersion = T.pack $ showVersion version
                , spec
                }
    client <- clientFor host token
    now <- getCurrentTime
    let input =
            PublishInput
                { step = options.step
                , flags =
                    PublishFlags
                        { unplayed = options.unplayed
                        , update = options.update
                        , lead = (cwd </>) <$> options.lead
                        , time = options.snapshotTime
                        , dryRun = options.dryRun
                        }
                , settings
                , now
                }
        pushes = if options.dryRun then PushesRefused else PushesSent
        releaseWrites :: (IOE :> es, Log :> es) => Eff (ReleaseWrites : es) a -> Eff es a
        releaseWrites = if options.dryRun then runReleaseWritesRefused else runReleaseWritesHttp client
    (printed, failure) <-
        runEff
            . runLogStderr invocation.common.verbosity
            . runReleasesHttp client
            . runRefsHttp client
            . runPullsHttp client
            . runDownloadsHttp client
            . runArchiveProcess
            . runFilesIO
            . runRepoWritesProcess pushes pc.checkout [host.tokenEnv]
            . runRepoProcess pc.checkout [host.tokenEnv]
            . runGitProcess [host.tokenEnv]
            . releaseWrites
            $ runPublish input
    T.putStr $ T.unlines printed
    for_ failure $ \e -> do
        T.hPutStrLn stderr $ "larp-tools: publish: " <> describePublishError settings e
        exitWith $ ExitFailure $ publishExitCode e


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
            . runLogStderr invocation.common.verbosity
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


-- | Run @pr open@ on a host: from its fork's branch into its upstream.
pullOpenHost :: Invocation -> PullOpenOptions -> Config -> HostConfig -> IO ()
pullOpenHost invocation options config host = do
    terms <- configuredTerms "pr open" config
    body <- readUtf8 "pr open" options.bodyFile
    client <- writeClient "pr open" options.dryRun host
    let input =
            OpenInput
                { upstream = host.repos.upstream
                , fork = host.repos.fork
                , headBranch = options.headBranch
                , commit = options.commit
                , base = options.base
                , title = options.title
                , body
                , draft = options.draft
                , terms
                , dryRun = options.dryRun
                }
        writes
            | options.dryRun = runPullWritesRefused
            | otherwise = runPullWritesHttp client
    result <-
        runEff
            . runLogStderr invocation.common.verbosity
            . runServerHttp client
            . runPullsHttp client
            . runRefsHttp client
            . writes
            $ openPull input
    pullResult "pr open" result


-- | Run @pr ready@ on a host's upstream.
pullReadyHost :: Invocation -> PullReadyOptions -> HostConfig -> IO ()
pullReadyHost invocation options host = do
    client <- writeClient "pr ready" options.dryRun host
    let writes
            | options.dryRun = runPullWritesRefused
            | otherwise = runPullWritesHttp client
    result <-
        runEff
            . runLogStderr invocation.common.verbosity
            . runServerHttp client
            . runPullsHttp client
            . writes
            $ readyPull ReadyInput {upstream = host.repos.upstream, number = options.number, dryRun = options.dryRun}
    pullResult "pr ready" result


-- | Print a @pr@ command's outcome, or its error and exit code.
pullResult :: Text -> Either Pull.PullError Pull.Outcome -> IO ()
pullResult name = \case
    Left failure -> do
        T.hPutStr stderr $ T.unlines $ map (("larp-tools: " <> name <> ": ") <>) $ T.lines $ describePullError failure
        exitWith $ ExitFailure $ pullExitCode failure
    Right outcome -> T.putStr $ Pull.renderOutcome outcome


-- | Run @comment@ on a host's upstream.
commentHost :: Invocation -> CommentOptions -> Config -> HostConfig -> IO ()
commentHost invocation options config host = do
    terms <- configuredTerms "comment" config
    body <- readUtf8 "comment" options.bodyFile >>= maybe (failWith $ "comment: the body file is empty: " <> T.pack options.bodyFile) pure . usableBody
    written <- floorSeconds <$> getModificationTime options.bodyFile
    client <- writeClient "comment" options.dryRun host
    let input =
            CommentInput
                { repo = host.repos.upstream
                , number = options.number
                , body
                , bodyWrittenAt = written
                , seenAfter = options.seenAfter
                , terms
                , dryRun = options.dryRun
                }
        writes
            | options.dryRun = runCommentWritesRefused
            | otherwise = runCommentWritesHttp client
    result <-
        runEff
            . runLogStderr invocation.common.verbosity
            . runServerHttp client
            . runIssuesHttp client
            . runReviewsHttp client
            . writes
            $ postComment input
    case result of
        Left failure -> do
            T.hPutStr stderr $ T.unlines $ map ("larp-tools: comment: " <>) $ T.lines $ describeCommentError failure
            exitWith $ ExitFailure $ commentExitCode failure
        Right outcome -> T.putStr $ renderCommentOutcome outcome


-- | Run @review request@ on a host's upstream.
reviewRequestHost :: Invocation -> ReviewRequestOptions -> HostConfig -> IO ()
reviewRequestHost invocation options host = do
    client <- writeClient "review request" options.dryRun host
    let input =
            RequestInput
                { repo = host.repos.upstream
                , number = options.number
                , users = options.users
                , dismissedByPush = options.dismissedByPush
                , dryRun = options.dryRun
                }
        writes
            | options.dryRun = runReviewerWritesRefused
            | otherwise = runReviewerWritesHttp client
    result <-
        runEff
            . runLogStderr invocation.common.verbosity
            . runPullsHttp client
            . runReviewsHttp client
            . writes
            $ requestReview input
    case result of
        Left failure -> do
            T.hPutStr stderr $ T.unlines $ map ("larp-tools: review request: " <>) $ T.lines $ describeRequestError failure
            exitWith $ ExitFailure $ requestExitCode failure
        Right outcome -> T.putStr $ renderRequestOutcome outcome


-- | Run @review dismiss@ on a host's upstream.
reviewDismissHost :: Invocation -> ReviewDismissOptions -> Config -> HostConfig -> IO ()
reviewDismissHost invocation options config host = do
    terms <- configuredTerms "review dismiss" config
    message <- readUtf8 "review dismiss" options.messageFile
    client <- writeClient "review dismiss" options.dryRun host
    let input =
            DismissInput
                { repo = host.repos.upstream
                , number = options.number
                , review = options.review
                , message
                , terms
                , dryRun = options.dryRun
                }
        writes
            | options.dryRun = runReviewerWritesRefused
            | otherwise = runReviewerWritesHttp client
    result <-
        runEff
            . runLogStderr invocation.common.verbosity
            . runServerHttp client
            . runPullsHttp client
            . runReviewsHttp client
            . writes
            $ dismiss input
    case result of
        Left failure -> do
            T.hPutStr stderr $ T.unlines $ map ("larp-tools: review dismiss: " <>) $ T.lines $ describeDismissError failure
            exitWith $ ExitFailure $ dismissExitCode failure
        Right outcome -> T.putStr $ renderDismissOutcome outcome


-- | The configured privacy terms, which every command that posts text
-- needs.
configuredTerms :: Text -> Config -> IO [Term]
configuredTerms name config =
    maybe (failWith $ name <> ": the config has no [review] privacy-terms") (pure . toList . (.privacyTerms)) config.review


-- | A file's text, which must be UTF-8.
readUtf8 :: Text -> FilePath -> IO Text
readUtf8 name file =
    try (BS.readFile file) >>= \case
        Left (e :: IOException) -> failWith $ name <> ": " <> T.pack (show e)
        Right raw -> either (const $ failWith $ name <> ": not UTF-8: " <> T.pack file) pure $ TE.decodeUtf8' raw


-- | A client for a command that writes: the token is required unless
-- the run is dry (a dry run reads with it if there is one).
writeClient :: Text -> Bool -> HostConfig -> IO Client
writeClient name dryRun host = do
    found <- readToken host.tokenEnv host.tokenFrom
    case found of
        Right (t, _) -> clientFor host $ Just t
        Left _ | dryRun -> clientFor host Nothing
        Left errs -> failWith $ name <> ": no token: " <> T.intercalate "; " (map describeTokenError $ toList errs)


-- | A file time to whole seconds, as the forge's times are.
floorSeconds :: UTCTime -> UTCTime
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
                        ( runLogStderr invocation.common.verbosity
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
        . runLogStderr invocation.common.verbosity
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
