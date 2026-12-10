{- | The executable: parse the command line, load the config and the token,
build the real interpreters, run the command, and turn its result into
output and an exit code.
-}
module Console.LarpTools.Main
    ( run
    ) where

import Control.Monad (when)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Traversable (for)
import Effectful (runEff)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Cli (Command (..), DoctorScope (..), Invocation (..), Parsed (..), parseArgs)
import LarpTools.Config
    ( Config (..)
    , HostConfig (..)
    , defaultConfigPath
    , describeConfigError
    , hostList
    , loadConfig
    , selectHost
    , spacingSeconds
    )
import LarpTools.Config.Token (Token, readToken)
import LarpTools.Doctor (DoctorInput (..), DoctorReport, TokenStatus (..), doctor, doctorPassed, renderDoctor)
import LarpTools.Forge.Effect.Server (runServerHttp)
import LarpTools.Forge.Http (Client, ClientSettings (..), newClient, systemClock)
import LarpTools.Forge.Http.Retry (defaultRetryPolicy)
import LarpTools.Forge.Types (HostId (..))
import LarpTools.Git (runGitProcess)
import LarpTools.Log (runLogStderr)


-- | Run the tool with the process's arguments. Exit codes: 0 done and every
-- check passed, 1 a check failed, 2 a usage or config error.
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
