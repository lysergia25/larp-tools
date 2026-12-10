{- | The executable: parse the command line, load the config and the token,
build the real interpreters, run the command, and turn its result into
output and an exit code.
-}
module Console.LarpTools.Main
    ( run
    ) where

import Data.Text (Text)
import Effectful (runEff)
import System.Environment (getArgs)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Cli (Command (..), Invocation (..), Parsed (..), parseArgs)
import LarpTools.Config
    ( Config (..)
    , HostConfig (..)
    , defaultConfigPath
    , describeConfigError
    , loadConfig
    , spacingSeconds
    )
import LarpTools.Config.Token (readToken)
import LarpTools.Doctor (DoctorInput (..), TokenStatus (..), doctor, doctorPassed, renderDoctor)
import LarpTools.Forge.Effect.Server (runServerHttp)
import LarpTools.Forge.Http (ClientSettings (..), newClient, systemClock)
import LarpTools.Forge.Http.Retry (defaultRetryPolicy)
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
    let host = config.host
    found <- readToken host.tokenEnv host.tokenFrom
    client <-
        newClient
            ClientSettings
                { hostId = host.hostId
                , baseUrl = host.baseUrl
                , userAgent = host.userAgent
                , token = fst <$> either (const Nothing) Just found
                , spacing = spacingSeconds host.spacing
                , clock = systemClock
                , retryPolicy = defaultRetryPolicy
                }
    case invocation.command of
        Doctor -> do
            let input =
                    DoctorInput
                        { configPath = path
                        , config
                        , token = either TokenMissing (TokenFound . snd) found
                        }
            report <-
                runEff
                    . runLogStderr invocation.verbosity
                    . runGitProcess [host.tokenEnv]
                    . runServerHttp client
                    $ doctor input
            T.putStr $ renderDoctor report
            exitWith $ if doctorPassed report then ExitSuccess else ExitFailure 1


-- | Print a usage or config error and exit 2.
failWith :: Text -> IO a
failWith message = do
    T.hPutStrLn stderr $ "larp-tools: " <> message
    exitWith $ ExitFailure 2
