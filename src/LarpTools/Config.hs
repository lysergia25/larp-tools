{- | The tool's configuration: one Forgejo host and the two repositories the
work concerns, read from a TOML file. Every value is validated as it is
read, and unknown keys are refused, so a typo fails at start rather than
silently falling back to a default. @config.example.toml@ shows every key.
-}
module LarpTools.Config
    ( Config (..)
    , HostConfig (..)
    , Repos (..)
    , Spacing
    , spacingSeconds
    , minimumSpacing
    , defaultUserAgent
    , defaultConfigPath
    , loadConfig
    , parseConfig
    , ConfigError (..)
    , describeConfigError
    ) where

import Control.Exception (IOException, try)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (NominalDiffTime)
import Data.Version (showVersion)
import System.Directory (XdgDirectory (XdgConfig), doesFileExist, getXdgDirectory)
import Toml (Result (..), decode)
import Toml.Schema
    ( FromValue (..)
    , Matcher
    , ParseTable
    , Value'
    , optKeyOf
    , parseTableFromValue
    , reqKey
    , reqKeyOf
    )

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Config.Token (EnvVar (..), TokenOrigin (..))
import LarpTools.Forge.Types
    ( BaseUrl
    , HostId (..)
    , RepoRef
    , UserAgent
    , mkBaseUrl
    , mkUserAgent
    , parseRepoRef
    )
import Paths_larp_tools (version)


-- | The whole file.
data Config = Config
    { host :: HostConfig
    , repos :: Repos
    }
    deriving stock (Eq, Show)


-- | The forge host (the @[host]@ table).
data HostConfig = HostConfig
    { hostId :: HostId
    , baseUrl :: BaseUrl
    , tokenEnv :: EnvVar
    -- ^ The variable that holds the token; the token itself is never in
    -- the file.
    , tokenFrom :: NonEmpty TokenOrigin
    -- ^ Where to look for that variable, in order.
    , userAgent :: UserAgent
    , spacing :: Spacing
    }
    deriving stock (Eq, Show)


-- | The repositories (the @[repos]@ table).
data Repos = Repos
    { upstream :: RepoRef
    -- ^ Where pull requests go.
    , fork :: RepoRef
    -- ^ The owner's fork: branches, releases.
    }
    deriving stock (Eq, Show)


-- | The least time between two requests to the host: at least
-- 'minimumSpacing', so no configuration can make the tool hammer the host.
newtype Spacing = Spacing NominalDiffTime
    deriving stock (Eq, Show)


-- | In seconds.
spacingSeconds :: Spacing -> NominalDiffTime
spacingSeconds (Spacing s) = s


-- | 0.3 seconds, the default and the floor.
minimumSpacing :: Spacing
minimumSpacing = Spacing 0.3


-- | @larp-tools/<package version>@.
defaultUserAgent :: UserAgent
defaultUserAgent =
    either (error . T.unpack) id
        . mkUserAgent
        $ "larp-tools/" <> T.pack (showVersion version)


-- | @$XDG_CONFIG_HOME/larp-tools/config.toml@.
defaultConfigPath :: IO FilePath
defaultConfigPath = getXdgDirectory XdgConfig "larp-tools/config.toml"


-- | Why the configuration could not be used.
data ConfigError
    = ConfigMissing FilePath
    | ConfigUnreadable FilePath Text
    | -- | The file is not valid TOML, or not the schema; every problem found.
      ConfigInvalid FilePath [Text]
    deriving stock (Eq, Show)


-- | One line per problem, naming the file.
describeConfigError :: ConfigError -> Text
describeConfigError = \case
    ConfigMissing path -> "no config at " <> T.pack path <> " (see config.example.toml)"
    ConfigUnreadable path why -> T.pack path <> ": " <> why
    ConfigInvalid path problems -> T.intercalate "\n" $ map ((T.pack path <> ": ") <>) problems


-- | Read and validate the file.
loadConfig :: FilePath -> IO (Either ConfigError Config)
loadConfig path = do
    exists <- doesFileExist path
    if not exists
        then pure $ Left $ ConfigMissing path
        else
            try (T.readFile path) >>= \case
                Left (e :: IOException) -> pure $ Left $ ConfigUnreadable path $ T.pack $ show e
                Right text -> pure $ either (Left . ConfigInvalid path) Right $ parseConfig text


-- | Validate a file's text. A key the schema does not know is an error, not
-- a warning.
parseConfig :: Text -> Either [Text] Config
parseConfig text = case decode text of
    Failure errs -> Left $ map T.pack errs
    Success [] (ConfigFile config) -> Right config
    Success warnings _ -> Left $ map T.pack warnings


-- | The file's decoder; the domain types stay free of TOML instances.
newtype ConfigFile = ConfigFile Config


instance FromValue ConfigFile where
    fromValue =
        parseTableFromValue $
            fmap ConfigFile $
                Config
                    <$> reqKeyOf "host" (parseTableFromValue hostTable)
                    <*> reqKeyOf "repos" (parseTableFromValue reposTable)


hostTable :: ParseTable l HostConfig
hostTable = do
    hostId <- HostId <$> reqKey "id"
    baseUrl <- reqKeyOf "url" $ validated mkBaseUrl
    tokenEnv <- EnvVar <$> reqKey "token-env"
    tokenFrom <- fromMaybe (FromEnv :| []) <$> optKeyOf "token-from" tokenOrigins
    userAgent <- fromMaybe defaultUserAgent <$> optKeyOf "user-agent" (validated mkUserAgent)
    spacing <- fromMaybe minimumSpacing <$> optKeyOf "spacing-ms" spacingFromMs
    pure HostConfig {hostId, baseUrl, tokenEnv, tokenFrom, userAgent, spacing}


-- | @token-from@: a non-empty list of @"env"@ and @"zshrc-local"@.
tokenOrigins :: Value' l -> Matcher l (NonEmpty TokenOrigin)
tokenOrigins v = do
    names <- fromValue v
    parsed <- traverse origin names
    maybe (fail "token-from: give at least one of \"env\", \"zshrc-local\"") pure $
        NE.nonEmpty parsed
  where
    origin :: Text -> Matcher l TokenOrigin
    origin = \case
        "env" -> pure FromEnv
        "zshrc-local" -> pure FromZshrcLocal
        other -> fail $ "token-from: unknown origin " <> show other


-- | @spacing-ms@: whole milliseconds, at least 'minimumSpacing'.
spacingFromMs :: Value' l -> Matcher l Spacing
spacingFromMs v = do
    ms <- fromValue v
    let seconds = fromInteger ms / 1000
    if seconds < spacingSeconds minimumSpacing
        then fail $ "spacing-ms: at least 300, not " <> show ms
        else pure $ Spacing seconds


reposTable :: ParseTable l Repos
reposTable = do
    upstream <- reqKeyOf "upstream" $ validated parseRepoRef
    fork <- reqKeyOf "fork" $ validated parseRepoRef
    pure Repos {upstream, fork}


-- | A text value through a validating constructor.
validated :: (Text -> Either Text a) -> Value' l -> Matcher l a
validated mk v = do
    raw <- fromValue v
    either (fail . T.unpack) pure $ mk raw
