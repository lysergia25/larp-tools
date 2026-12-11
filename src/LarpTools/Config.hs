{- | The tool's configuration: the forge hosts (Forgejo or GitHub), each with the two
repositories the work concerns there, and which host a run uses by
default; read from a TOML file. Every value is validated as it is read,
and unknown keys are refused, so a typo fails at start rather than
silently falling back to a default. @config.example.toml@ shows every key.
The first, single-host shape (@[host]@ and @[repos]@) is still read, as
one host that is the default.
-}
module LarpTools.Config
    ( Config (..)
    , ReviewConfig (..)
    , PublishConfig (..)
    , ShaderConfig (..)
    , CpuConfig (..)
    , Hosts
    , mkHosts
    , defaultHostId
    , hostList
    , selectHost
    , HostConfig (..)
    , Repos (..)
    , Spacing
    , spacingSeconds
    , minimumSpacing
    , defaultUserAgent
    , defaultConfigPath
    , loadConfig
    , parseConfig
    , requirePrivacyTerms
    , ConfigError (..)
    , describeConfigError
    ) where

import Control.Exception (IOException, try)
import Control.Monad (when)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Maybe (fromMaybe, isJust)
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
    , mapOf
    , optKey
    , optKeyOf
    , parseTableFromValue
    , reqKey
    , reqKeyOf
    )
import Toml.Schema.ParseTable (KeyAlt (..), liftMatcher, pickKey)

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Config.Token (EnvVar (..), GhAccount (..), TokenOrigin (..), TokenSource (..))
import LarpTools.Cpu.CoreChoice (CoreChoice (..), parseCoreChoice)
import LarpTools.Forge.Kind (ForgeKind (..), parseForgeKind)
import LarpTools.Forge.Types
    ( BaseUrl
    , BranchName (..)
    , HostId (..)
    , Login (..)
    , Owner (..)
    , RepoRef (..)
    , UserAgent
    , baseHost
    , mkBaseUrl
    , mkUserAgent
    , parseRepoRef
    )
import LarpTools.IOProblem (IOProblem, describeIOProblem, ioProblem)
import LarpTools.Publish.Numbers (NumberShift, mkNumberShift, noShift)
import LarpTools.Review.Privacy (Term, mkTerm)
import Paths_larp_tools (version)


-- | The whole file.
data Config = Config
    { hosts :: Hosts
    , review :: Maybe ReviewConfig
    -- ^ Only @review post@ needs it, and refuses to run without it.
    , publish :: Maybe PublishConfig
    -- ^ Only @publish@ needs it, and refuses to run without it.
    , shader :: Maybe ShaderConfig
    -- ^ @shader info@'s defaults.
    , cpu :: Maybe CpuConfig
    -- ^ Where parallel work runs ("LarpTools.Cpu").
    }
    deriving stock (Eq, Show)


-- | @[shader]@: this machine's paths for @shader info@.
data ShaderConfig = ShaderConfig
    { shaderFile :: Maybe FilePath
    -- ^ The title's shader file (@file@).
    , shaderCheckout :: Maybe FilePath
    -- ^ The larp checkout revisions are named in (@repo@).
    }
    deriving stock (Eq, Show)


-- | @[cpu]@: the CPU policy's settings.
data CpuConfig = CpuConfig
    { defaultCores :: CoreChoice
    -- ^ What a command takes without @--cores@ (@default@; @auto@).
    , gameRunning :: Maybe FilePath
    -- ^ A program that exits 0 while the game runs and 1 when it does not
    -- (@game-running@); without it, @auto@ cannot tell and keeps to the
    -- efficiency cores.
    }
    deriving stock (Eq, Show)


-- | What publishing needs (the @[publish]@ table): this machine's paths
-- and the names of our branches.
data PublishConfig = PublishConfig
    { checkout :: FilePath
    -- ^ The local larp checkout play is built in (@repo@).
    , playList :: FilePath
    -- ^ @play-branches.txt@.
    , installTemplate :: FilePath
    -- ^ The install text's template (@INSTALL.md@).
    , switches :: FilePath
    -- ^ The help-test settings (@switches.txt@).
    , playedInstall :: Maybe FilePath
    -- ^ The played install (@Larp-play@), unless @--play@ names one.
    , out :: Maybe FilePath
    -- ^ The out folder, unless @--out@ names one.
    , branchOwner :: Text
    -- ^ The owner part of our branch names (@<owner>/harden-<N>@) and the
    -- login of our pull requests upstream.
    , playBranch :: BranchName
    -- ^ Default: @<branch-owner>/play@.
    , publicTextTerms :: [Term]
    -- ^ Text the release's public texts must not hold (as privacy terms
    -- match); empty by default.
    }
    deriving stock (Eq, Show)


-- | What posting reviews needs (the @[review]@ table).
newtype ReviewConfig = ReviewConfig
    { privacyTerms :: NonEmpty Term
    -- ^ Text that must not appear in a posted review (see
    -- "LarpTools.Review.Privacy").
    }
    deriving stock (Eq, Show)


-- | The configured hosts and the default among them; built by 'mkHosts',
-- so the default is always one of the hosts.
data Hosts = Hosts
    { byId :: Map Text HostConfig
    , defaultId :: HostId
    }
    deriving stock (Eq, Show)


-- | Hosts from their configs and the default's id. Refuses a repeated id
-- and a default that names no host.
mkHosts :: NonEmpty HostConfig -> HostId -> Either Text Hosts
mkHosts configs defaultId
    | Map.size byId /= length configs = Left "a host id is given twice"
    | not (Map.member defaultId.unHostId byId) =
        Left $ "default-host " <> defaultId.unHostId <> " is not a host; " <> knownIds byId
    | otherwise = Right Hosts {byId, defaultId}
  where
    byId = Map.fromList [(c.hostId.unHostId, c) | c <- NE.toList configs]


-- | The host a run uses when @--host@ is not given.
defaultHostId :: Hosts -> HostId
defaultHostId hosts = hosts.defaultId


-- | Every host, by id.
hostList :: Hosts -> NonEmpty HostConfig
hostList hosts = NE.fromList $ Map.elems hosts.byId


-- | The named host, or the default for 'Nothing'. An unknown id is
-- 'UnknownHost', listing the known ones.
selectHost :: Maybe HostId -> Hosts -> Either ConfigError HostConfig
selectHost wanted hosts =
    maybe (Left $ UnknownHost hostId $ map HostId $ Map.keys hosts.byId) Right $
        Map.lookup hostId.unHostId hosts.byId
  where
    hostId = fromMaybe hosts.defaultId wanted


-- | "known hosts: a, b".
knownIds :: Map Text a -> Text
knownIds byId = "known hosts: " <> T.intercalate ", " (Map.keys byId)


-- | One forge host (a @[hosts.<id>]@ table) and its repositories.
data HostConfig = HostConfig
    { hostId :: HostId
    -- ^ The table's key; error messages use it.
    , forge :: ForgeKind
    -- ^ The software the host runs (@kind@; Forgejo by default).
    , baseUrl :: BaseUrl
    , tokenSource :: TokenSource
    -- ^ Where the token comes from (@token-env@ and @token-from@, or
    -- @gh-user@); the token itself is never in the file.
    , userAgent :: UserAgent
    , spacing :: Spacing
    , repos :: Repos
    , gitUser :: Login
    -- ^ The account the token belongs to, which pushes to the fork and
    -- makes our releases there; by default the fork's owner.
    , forkRemote :: Maybe Text
    -- ^ The local larp checkout's git remote for the fork, which
    -- @publish@ pushes to.
    , numberShift :: NumberShift
    -- ^ How the host numbers imported pull requests and issues.
    }
    deriving stock (Eq, Show)


-- | A host's repositories (its @repos@ table).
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
    | ConfigUnreadable FilePath IOProblem
    | -- | The file is not valid TOML, or not the schema; every problem found.
      ConfigInvalid FilePath [Text]
    | -- | @--host@ named no configured host: the name, then the known ones.
      UnknownHost HostId [HostId]
    | -- | A command that posts text needs @[review] privacy-terms@.
      NoPrivacyTerms
    deriving stock (Eq, Show)


-- | One line per problem, naming the file.
describeConfigError :: ConfigError -> Text
describeConfigError = \case
    ConfigMissing path -> "no config at " <> T.pack path <> " (see config.example.toml)"
    ConfigUnreadable path problem -> T.pack path <> ": " <> describeIOProblem problem
    ConfigInvalid path problems -> T.intercalate "\n" $ map ((T.pack path <> ": ") <>) problems
    UnknownHost wanted known ->
        "no host "
            <> wanted.unHostId
            <> " in the config; known hosts: "
            <> T.intercalate ", " (map (.unHostId) known)
    NoPrivacyTerms -> "the config has no [review] privacy-terms"


-- | The privacy terms every text the tool posts is scanned for.
requirePrivacyTerms :: Config -> Either ConfigError (NonEmpty Term)
requirePrivacyTerms config = maybe (Left NoPrivacyTerms) (Right . (.privacyTerms)) config.review


-- | Read and validate the file.
loadConfig :: FilePath -> IO (Either ConfigError Config)
loadConfig path = do
    exists <- doesFileExist path
    if not exists
        then pure $ Left $ ConfigMissing path
        else
            try (T.readFile path) >>= \case
                Left (e :: IOException) -> pure $ Left $ ConfigUnreadable path $ ioProblem e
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
    fromValue = parseTableFromValue $ ConfigFile <$> configTable


-- | The hosts in either shape, and the optional @[review]@ table.
configTable :: ParseTable l Config
configTable = do
    hosts <- hostsTable
    review <- optKeyOf "review" $ parseTableFromValue reviewTable
    publish <- optKeyOf "publish" $ parseTableFromValue publishTable
    shader <- optKeyOf "shader" $ parseTableFromValue shaderTable
    cpu <- optKeyOf "cpu" $ parseTableFromValue cpuTable
    pure Config {hosts, review, publish, shader, cpu}


-- | @[shader]@: optional @file@ and @repo@, absolute paths.
shaderTable :: ParseTable l ShaderConfig
shaderTable = do
    shaderFile <- optKeyOf "file" absolutePath
    shaderCheckout <- optKeyOf "repo" absolutePath
    pure ShaderConfig {shaderFile, shaderCheckout}


-- | @[cpu]@: @default@ (auto, all, e or a CPU list) and @game-running@.
cpuTable :: ParseTable l CpuConfig
cpuTable = do
    defaultCores <- fromMaybe AutoCores <$> optKeyOf "default" (validated parseCoreChoice)
    gameRunning <- optKeyOf "game-running" absolutePath
    pure CpuConfig {defaultCores, gameRunning}


-- | An absolute path: the tool runs from any folder.
absolutePath :: Value' l -> Matcher l FilePath
absolutePath = validated $ \p -> if "/" `T.isPrefixOf` p then Right (T.unpack p) else Left $ "not an absolute path: " <> p


-- | @[publish]@.
publishTable :: ParseTable l PublishConfig
publishTable = do
    checkout <- reqKeyOf "repo" path
    playList <- reqKeyOf "play-list" path
    installTemplate <- reqKeyOf "install-template" path
    switches <- reqKeyOf "switches" path
    playedInstall <- optKeyOf "played-install" path
    out <- optKeyOf "out" path
    branchOwner <- reqKeyOf "branch-owner" $ validated (mkLoginText "branch-owner")
    playBranch <- maybe (BranchName $ branchOwner <> "/play") BranchName <$> optKeyOf "play-branch" (validated nonEmpty)
    raw <- fromMaybe [] <$> optKey "public-text-terms"
    publicTextTerms <- either (fail . T.unpack) pure $ traverse mkTerm raw
    pure PublishConfig {checkout, playList, installTemplate, switches, playedInstall, out, branchOwner, playBranch, publicTextTerms}
  where
    path = absolutePath
    nonEmpty t = if T.null t then Left "give a value, not an empty one" else Right t


-- | @[review]@: @privacy-terms@, a non-empty list.
reviewTable :: ParseTable l ReviewConfig
reviewTable = do
    raw <- reqKey "privacy-terms"
    terms <- either (fail . T.unpack) pure $ traverse mkTerm raw
    maybe (fail "privacy-terms: give at least one term") (pure . ReviewConfig) $ NE.nonEmpty terms


-- | The current shape (@default-host@ and @[hosts.<id>]@ tables), or the
-- first one (@[host]@ with an @id@, and @[repos]@) read as a single host
-- that is the default.
hostsTable :: ParseTable l Hosts
hostsTable =
    pickKey
        [ Key "hosts" $ pure . Left
        , Key "host" $ pure . Right
        , Else $ fail "give default-host and [hosts.<id>] tables (see config.example.toml)"
        ]
        >>= \case
            Left hostsValue -> do
                legacy <- optKeyOf "host" $ const $ pure ()
                when (isJust legacy) $
                    fail "give [hosts.<id>] tables or the single-host [host] table, not both"
                defaultId <- HostId <$> reqKey "default-host"
                byKey <- liftMatcher $ mapOf (\_ key -> pure key) (parseTableFromValue . hostTable . HostId) hostsValue
                configs <- maybe (fail "[hosts] is empty: give at least one host") pure $ NE.nonEmpty $ Map.elems byKey
                either (fail . T.unpack) pure $ mkHosts configs defaultId
            Right hostValue -> do
                repos <- reqKeyOf "repos" $ parseTableFromValue reposTable
                config <- liftMatcher $ parseTableFromValue (legacyHostTable repos) hostValue
                either (fail . T.unpack) pure $ mkHosts (config :| []) config.hostId


-- | A @[hosts.<id>]@ table: the connection keys and a @repos@ table.
hostTable :: HostId -> ParseTable l HostConfig
hostTable hostId = do
    repos <- reqKeyOf "repos" $ parseTableFromValue reposTable
    hostFields hostId repos


-- | The first shape's @[host]@ table, which names itself with @id@.
legacyHostTable :: Repos -> ParseTable l HostConfig
legacyHostTable repos = do
    hostId <- HostId <$> reqKey "id"
    hostFields hostId repos


-- | The keys every host table has.
hostFields :: HostId -> Repos -> ParseTable l HostConfig
hostFields hostId repos = do
    forge <- fromMaybe Forgejo <$> optKeyOf "kind" (validated parseForgeKind)
    baseUrl <- reqKeyOf "url" $ validated mkBaseUrl
    tokenEnv <- optKey "token-env"
    tokenFrom <- optKeyOf "token-from" tokenOrigins
    ghUser <- optKeyOf "gh-user" $ validated $ mkLoginText "gh-user"
    tokenSource <-
        either (fail . T.unpack) pure $
            tokenSourceOf forge (baseHost baseUrl) tokenEnv tokenFrom ghUser
    userAgent <- fromMaybe defaultUserAgent <$> optKeyOf "user-agent" (validated mkUserAgent)
    spacing <- fromMaybe minimumSpacing <$> optKeyOf "spacing-ms" spacingFromMs
    gitUser <- maybe (Login repos.fork.owner.unOwner) Login <$> optKeyOf "git-user" (validated (mkLoginText "git-user"))
    forkRemote <- optKeyOf "fork-remote" $ validated $ \r -> if T.null r || T.any (== ' ') r then Left ("fork-remote: not a remote name: " <> r) else Right r
    numberShift <- fromMaybe noShift <$> optKeyOf "number-shift" (parseTableFromValue shiftTable)
    pure HostConfig {hostId, forge, baseUrl, tokenSource, userAgent, spacing, repos, gitUser, forkRemote, numberShift}


-- | The host's one token source, from the keys given: @token-env@ (with
-- @token-from@, by default this process's environment), or @gh-user@ on a
-- GitHub host (gh holds only GitHub logins); never both, never neither.
tokenSourceOf :: ForgeKind -> Text -> Maybe Text -> Maybe (NonEmpty TokenOrigin) -> Maybe Text -> Either Text TokenSource
tokenSourceOf forge hostname tokenEnv tokenFrom ghUser = case (tokenEnv, ghUser) of
    (Just _, Just _) -> Left "give token-env or gh-user, not both"
    (Nothing, Nothing) -> Left "give token-env (the token's variable) or, on a github host, gh-user"
    (Just var, Nothing)
        | T.null var -> Left "token-env: give a variable name, not an empty one"
        | otherwise -> Right $ FromEnvVar (EnvVar var) (fromMaybe (FromEnv :| []) tokenFrom)
    (Nothing, Just user)
        | forge /= GitHub -> Left "gh-user: only a github host takes its token from gh; give token-env"
        | Just _ <- tokenFrom -> Left "token-from goes with token-env; gh-user reads gh's own login"
        | otherwise -> Right $ FromGh GhAccount {hostname, user}


-- | @number-shift = { from = N, by = M }@: imported numbers from N on are
-- M higher on the host.
shiftTable :: ParseTable l NumberShift
shiftTable = do
    from <- reqKey "from"
    by <- reqKey "by"
    when (from < 1 || by < (1 :: Integer)) $ fail "number-shift: from and by must be whole numbers above 0"
    either fail pure $ mkNumberShift (fromInteger from) (fromInteger by)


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


-- | A login as the forge spells them: letters, digits, @-@, @_@ and @.@.
mkLoginText :: Text -> Text -> Either Text Text
mkLoginText key raw
    | not (T.null raw) && T.all (\c -> isAsciiUpper c || isAsciiLower c || isDigit c || c `elem` ['-', '_', '.']) raw = Right raw
    | otherwise = Left $ key <> ": not a user name: " <> raw


-- | A text value through a validating constructor.
validated :: (Text -> Either Text a) -> Value' l -> Matcher l a
validated mk v = do
    raw <- fromValue v
    either (fail . T.unpack) pure $ mk raw
