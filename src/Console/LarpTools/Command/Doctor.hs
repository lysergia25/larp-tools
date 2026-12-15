{- | @larp-tools doctor@: the checks on the selected host, or on every
configured one.
-}
module Console.LarpTools.Command.Doctor
    ( run
    ) where

import Control.Monad (when)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Traversable (for)
import System.Exit (ExitCode (..), exitWith)

import Data.Text.IO qualified as T

import Console.LarpTools.Print (putStyled)
import Console.LarpTools.Setup (HostRun (..), forHost)
import Console.LarpTools.Stack (clientFor, hostToken, runForge)
import LarpTools.Cli.Types (Common, DoctorScope (..))
import LarpTools.Config (Config (..), HostConfig (..), hostList)
import LarpTools.Doctor (DoctorInput (..), DoctorReport, TokenStatus (..), doctor, doctorPassed, renderDoctor)
import LarpTools.Forge.Types (HostId (..))


-- | Check each host in scope, a heading per host when there are several;
-- exit 1 unless every check passed.
run :: Common -> DoctorScope -> IO ()
run common scope = do
    setting <- forHost common
    let hosts = case scope of
            SelectedHost -> setting.host :| []
            AllHosts -> hostList setting.config.hosts
        several = length hosts > 1
    passed <- for hosts $ \host -> do
        when several $ T.putStrLn $ "== " <> host.hostId.unHostId
        report <- checkHost setting host
        putStyled common $ renderDoctor report
        pure $ doctorPassed report
    exitWith $ if and passed then ExitSuccess else ExitFailure 1


-- | The doctor's checks on one host, with that host's token.
checkHost :: HostRun -> HostConfig -> IO DoctorReport
checkHost setting host = do
    found <- hostToken host
    client <- clientFor host $ fst <$> either (const Nothing) Just found
    let input =
            DoctorInput
                { configPath = setting.configPath
                , host
                , token = either TokenMissing (TokenFound . snd) found
                }
    runForge setting.verbosity host client $ doctor input
