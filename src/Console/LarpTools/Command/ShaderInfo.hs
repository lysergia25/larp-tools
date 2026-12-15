{- | @larp-tools shader info@: the config is optional (its @[shader]@ and
@[cpu]@ tables give defaults); no host is used.
-}
module Console.LarpTools.Command.ShaderInfo
    ( run
    ) where

import Control.Applicative ((<|>))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Maybe (fromMaybe)
import Effectful (runEff)
import Paths_larp_tools (getDataFileName)
import System.Directory (XdgDirectory (XdgCache), getCurrentDirectory, getXdgDirectory)

import Data.ByteString.Lazy.Char8 qualified as LBC

import Console.LarpTools.Exit (exitWithCode, failCommand, usageError)
import Console.LarpTools.Print (putStyled)
import Console.LarpTools.Setup (optionalConfig)
import LarpTools.Cli.Types (Common, ShaderInfoOptions (..))
import LarpTools.Config (Config (..), CpuConfig (..), ShaderConfig (..))
import LarpTools.Cpu (runMachineIO)
import LarpTools.Cpu.CoreChoice (CoreChoice (..))
import LarpTools.Shader.Adapter (AdapterSetup (..), runShaderAdapterIO)
import LarpTools.Shader.Info (InfoInput (..), describeInfoError, infoErrorExitCode, reportExitCode, shaderInfo)
import LarpTools.Shader.Render (infoJson, renderInfo)
import LarpTools.Shader.Settings (resolveSettings)


-- | Run @shader info@.
run :: Common -> ShaderInfoOptions -> IO ()
run common options = do
    config <- optionalConfig common
    let shaderTable = config >>= (.shader)
        cpuTable = config >>= (.cpu)
    shaders <-
        maybe (usageError "shader info: give --shaders FILE, or file in the config's [shader] table") pure $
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
        Left failure -> failCommand "shader info" (describeInfoError failure) (infoErrorExitCode failure)
        Right report -> do
            if options.json
                then LBC.putStrLn $ encodePretty $ infoJson report
                else putStyled common $ renderInfo report
            exitWithCode $ reportExitCode report
