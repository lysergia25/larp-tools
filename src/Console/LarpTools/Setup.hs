{- | What a run reads before its command: the config and the host it
selects, the release spec, and the files the command line names. Each
failure is a usage or config error (exit 2).
-}
module Console.LarpTools.Setup
    ( HostRun (..)
    , forHost
    , optionalConfig
    , loadReleaseSpec
    , readUtf8
    , requireTerms
    ) where

import Control.Exception (IOException, try)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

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


-- | A file's text, which must be UTF-8.
readUtf8 :: Text -> FilePath -> IO Text
readUtf8 name file =
    try (BS.readFile file) >>= \case
        Left (e :: IOException) -> usageError $ name <> ": " <> T.pack (show e)
        Right raw -> either (const $ usageError $ name <> ": not UTF-8: " <> T.pack file) pure $ TE.decodeUtf8' raw


-- | The configured privacy terms, which every command that posts text
-- needs.
requireTerms :: Text -> Config -> IO (NonEmpty Term)
requireTerms name config = either (usageError . ((name <> ": ") <>) . describeConfigError) pure $ requirePrivacyTerms config
