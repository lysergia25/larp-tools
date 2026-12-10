{- | What a run reads before its command: the config and the host it
selects, the release spec, and the files the command line names. Each
failure is a usage or config error (exit 2).
-}
module Console.LarpTools.Setup
    ( HostRun (..)
    , forHost
    , optionalConfig
    , loadReleaseSpec
    , requireInput
    , requireTerms
    ) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

import Console.LarpTools.Exit (usageError)
import LarpTools.Cli.Types (Common (..))
import LarpTools.Config
    ( Config (..)
    , ConfigError (..)
    , HostConfig
    , defaultConfigPath
    , describeConfigError
    , loadConfig
    , requirePrivacyTerms
    , selectHost
    )
import LarpTools.Input (InputError, describeInputError)
import LarpTools.Log (Verbosity)
import LarpTools.Release.Spec (ReleaseSpec, defaultSpecPath, loadSpec)
import LarpTools.Review.Privacy (Term)


-- | A forge command's setting: the config (and where it was read), the
-- host the run uses, and how much to log.
data HostRun = HostRun
    { configPath :: FilePath
    , config :: Config
    , host :: HostConfig
    , verbosity :: Verbosity
    }


-- | Load the config (@--config@'s, else the default path) and select the
-- host (@--host@, else the default).
forHost :: Common -> IO HostRun
forHost common = do
    configPath <- maybe defaultConfigPath pure common.configFile
    config <- loadConfig configPath >>= either (usageError . describeConfigError) pure
    host <- either (usageError . describeConfigError) pure $ selectHost common.selectedHost config.hosts
    pure HostRun {configPath, config, host, verbosity = common.verbosity}


-- | The config, for the commands that need none: @--config@'s (which
-- must load), else the default file if there is one.
optionalConfig :: Common -> IO (Maybe Config)
optionalConfig common = case common.configFile of
    Just path -> Just <$> (loadConfig path >>= either (usageError . describeConfigError) pure)
    Nothing ->
        defaultConfigPath >>= loadConfig >>= \case
            Left (ConfigMissing _) -> pure Nothing
            Left failure -> usageError $ describeConfigError failure
            Right c -> pure $ Just c


-- | The release spec installed with the tool; the prefix names the
-- command.
loadReleaseSpec :: Text -> IO ReleaseSpec
loadReleaseSpec prefix = defaultSpecPath >>= loadSpec >>= either (usageError . ((prefix <> "the release spec: ") <>)) pure


-- | A file the command line names, read; its error is a usage error,
-- prefixed with the command's words.
requireInput :: Text -> IO (Either InputError a) -> IO a
requireInput name action = action >>= either (usageError . ((name <> ": ") <>) . describeInputError) pure


-- | The configured privacy terms, which every command that posts text
-- needs.
requireTerms :: Text -> Config -> IO (NonEmpty Term)
requireTerms name config = either (usageError . ((name <> ": ") <>) . describeConfigError) pure $ requirePrivacyTerms config
