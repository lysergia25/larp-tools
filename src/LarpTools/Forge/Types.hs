{- | The small values every forge module shares: hosts, repositories,
people, commits and numbers. Each is a newtype or a validated type, so a
login cannot be passed where a branch is expected, and a value that
exists has already been checked.
-}
module LarpTools.Forge.Types
    ( -- * Hosts
      HostId (..)
    , BaseUrl
    , mkBaseUrl
    , baseUri
    , baseHost
    , renderBaseUrl
    , UserAgent
    , mkUserAgent
    , renderUserAgent

      -- * Repositories
    , RepoRef (..)
    , Owner (..)
    , RepoName (..)
    , parseRepoRef
    , renderRepoRef
    , repoGitUrl
    , repoSegments

      -- * Values on the forge
    , ForgeNumber (..)
    , Login (..)
    , TeamName (..)
    , BranchName (..)
    , LabelName (..)
    , Tag (..)
    , Sha
    , mkSha
    , renderSha
    , shortSha
    , ShaPrefix
    , mkShaPrefix
    , renderShaPrefix
    , shaHasPrefix
    , ServerVersion (..)
    , renderTimestamp

      -- * API requests
    , HttpMethod (..)
    , ApiPath
    , ApiRoot (..)
    , apiPath
    , packagesPath
    , uploadsPath
    , graphqlPath
    , apiPathRoot
    , apiPathPieces
    , renderApiPath
    ) where

import Data.Char (isDigit, isHexDigit, isLower)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Time (UTCTime, defaultTimeLocale, formatTime)
import Numeric.Natural (Natural)
import Text.URI (URI)

import Data.Text qualified as T
import Text.URI qualified as URI


-- | The config's name for a host, such as @exzotik@; error messages use it.
newtype HostId = HostId {unHostId :: Text}
    deriving stock (Eq, Show)


-- | A forge's web root, such as @https://larp.exzotikfruit.com@ or
-- @https://github.com@. Its repositories are under @/owner/name.git@; where
-- its API is depends on the forge ("LarpTools.Forge.Http").
newtype BaseUrl = BaseUrl URI
    deriving stock (Eq, Show)


-- | Accept an @https@ URL with no path, query or fragment. Plain @http@ is
-- accepted only for a loopback host (@localhost@, @127.0.0.1@), where a
-- test server runs: the token never crosses a network unencrypted.
mkBaseUrl :: Text -> Either Text BaseUrl
mkBaseUrl raw = do
    uri <-
        either (const $ Left $ "not a URL: " <> raw) Right
            . URI.mkURI
            $ T.dropWhileEnd (== '/') raw
    scheme <- maybe (Left $ "no scheme in " <> raw) (Right . URI.unRText) $ URI.uriScheme uri
    host <- case URI.uriAuthority uri of
        Right auth -> Right $ URI.unRText $ URI.authHost auth
        Left _ -> Left $ "no host in " <> raw
    let loopback = host `elem` ["localhost", "127.0.0.1"]
        extra = isJust (URI.uriPath uri) || not (null $ URI.uriQuery uri) || isJust (URI.uriFragment uri)
    case () of
        _
            | scheme /= "https" && not (scheme == "http" && loopback) ->
                Left $ "the URL must use https: " <> raw
            | extra -> Left $ "the URL must have no path, query or fragment: " <> raw
            | otherwise -> Right $ BaseUrl uri


-- | The URL as a 'URI', for building requests under it.
baseUri :: BaseUrl -> URI
baseUri (BaseUrl uri) = uri


-- | The URL's host name, such as @github.com@.
baseHost :: BaseUrl -> Text
baseHost (BaseUrl uri) = either (const "") (URI.unRText . URI.authHost) $ URI.uriAuthority uri


-- | The URL as configured.
renderBaseUrl :: BaseUrl -> Text
renderBaseUrl (BaseUrl uri) = URI.render uri


-- | The User-Agent sent with every request. Cloudflare in front of the
-- host challenges browser-like and default tool agents, and the tool names
-- itself rather than imitate either.
newtype UserAgent = UserAgent Text
    deriving stock (Eq, Show)


-- | Accept @larp-tools/<version>@ with an optional suffix; refuse anything
-- that mentions Mozilla or curl, so the tool never poses as a browser or
-- as the challenged default.
mkUserAgent :: Text -> Either Text UserAgent
mkUserAgent ua
    | not ("larp-tools/" `T.isPrefixOf` ua) || T.length ua <= T.length "larp-tools/" =
        Left $ "the user agent must be larp-tools/<version>: " <> ua
    | any (`T.isInfixOf` T.toLower ua) ["mozilla", "curl"] =
        Left $ "the user agent must not imitate a browser or curl: " <> ua
    | otherwise = Right $ UserAgent ua


-- | The header value.
renderUserAgent :: UserAgent -> Text
renderUserAgent (UserAgent ua) = ua


-- | A repository on the forge, such as @larpcity/larp@.
data RepoRef = RepoRef
    { owner :: Owner
    , name :: RepoName
    }
    deriving stock (Eq, Ord, Show)


-- | The user or organisation that owns a repository.
newtype Owner = Owner {unOwner :: Text}
    deriving stock (Eq, Ord, Show)


-- | A repository's name within its owner.
newtype RepoName = RepoName {unRepoName :: Text}
    deriving stock (Eq, Ord, Show)


-- | Read @owner/name@; both parts must be non-empty and contain no further
-- slash.
parseRepoRef :: Text -> Either Text RepoRef
parseRepoRef raw = case T.splitOn "/" raw of
    [o, n] | not (T.null o) && not (T.null n) -> Right $ RepoRef (Owner o) (RepoName n)
    _ -> Left $ "not owner/name: " <> raw


-- | @owner/name@.
renderRepoRef :: RepoRef -> Text
renderRepoRef r = r.owner.unOwner <> "/" <> r.name.unRepoName


-- | The repository's clone URL on the forge: @<base>/<owner>/<name>.git@.
repoGitUrl :: BaseUrl -> RepoRef -> Text
repoGitUrl base r =
    T.dropWhileEnd (== '/') (renderBaseUrl base) <> "/" <> renderRepoRef r <> ".git"


-- | @repos/<owner>/<name>@ as API path segments, the prefix of every
-- repository endpoint.
repoSegments :: RepoRef -> [Text]
repoSegments r = ["repos", r.owner.unOwner, r.name.unRepoName]


-- | An issue or pull request number on the forge.
newtype ForgeNumber = ForgeNumber {unForgeNumber :: Natural}
    deriving stock (Eq, Ord, Show)


-- | A user's login.
newtype Login = Login {unLogin :: Text}
    deriving stock (Eq, Ord, Show)


-- | A team's name, for reviews requested from a team.
newtype TeamName = TeamName {unTeamName :: Text}
    deriving stock (Eq, Show)


-- | A branch's name, without @refs/heads/@.
newtype BranchName = BranchName {unBranchName :: Text}
    deriving stock (Eq, Ord, Show)


-- | A label's name.
newtype LabelName = LabelName {unLabelName :: Text}
    deriving stock (Eq, Ord, Show)


-- | A git tag's name, such as @v1.3.1-linux-rc.3@.
newtype Tag = Tag {unTag :: Text}
    deriving stock (Eq, Ord, Show)


-- | A full commit id: 40 (SHA-1) or 64 (SHA-256) lowercase hex digits.
newtype Sha = Sha Text
    deriving stock (Eq, Ord, Show)


-- | Accept a full lowercase hex commit id; abbreviations are refused.
mkSha :: Text -> Either Text Sha
mkSha raw
    | T.length raw `elem` [40, 64] && T.all lowerHex raw = Right $ Sha raw
    | otherwise = Left $ "not a full commit id: " <> raw


-- | The 40 or 64 hex digits.
renderSha :: Sha -> Text
renderSha (Sha s) = s


-- | The first eight hex digits, as people quote a commit.
shortSha :: Sha -> Text
shortSha (Sha s) = T.take 8 s


-- | The start of a commit id, as a person or a note gives it: 7 to 64
-- lowercase hex digits.
newtype ShaPrefix = ShaPrefix Text
    deriving stock (Eq, Ord, Show)


-- | Accept 7 to 64 lowercase hex digits.
mkShaPrefix :: Text -> Either Text ShaPrefix
mkShaPrefix raw
    | T.length raw >= 7 && T.length raw <= 64 && T.all lowerHex raw = Right $ ShaPrefix raw
    | otherwise = Left $ "not a commit id prefix (7 to 64 lowercase hex digits): " <> raw


-- | The digits as given.
renderShaPrefix :: ShaPrefix -> Text
renderShaPrefix (ShaPrefix p) = p


-- | Whether the commit id starts with the prefix.
shaHasPrefix :: ShaPrefix -> Sha -> Bool
shaHasPrefix (ShaPrefix p) (Sha s) = p `T.isPrefixOf` s


-- | Lowercase hex: what full ids and prefixes are made of.
lowerHex :: Char -> Bool
lowerHex c = isHexDigit c && (isDigit c || isLower c)


-- | A time as the forge writes one: RFC 3339 in UTC, whole seconds.
renderTimestamp :: UTCTime -> Text
renderTimestamp = T.pack . formatTime defaultTimeLocale "%Y-%m-%dT%H:%M:%SZ"


-- | What the server's @/version@ reports, such as @17.0.2+gitea-1.22.0@.
newtype ServerVersion = ServerVersion {unServerVersion :: Text}
    deriving stock (Eq, Show)


-- | The methods the tool sends.
data HttpMethod
    = HttpGet
    | HttpPost
    | HttpPatch
    | HttpDelete
    | HttpPut
    deriving stock (Eq, Show, Bounded, Enum)


-- | A path on the forge, as segments under one of its API roots. It holds
-- no host, query or credentials, so it is safe in logs and errors; the
-- client resolves the root for the host's forge.
data ApiPath = ApiPath ApiRoot [Text]
    deriving stock (Eq, Show)


-- | Which root a path is under.
data ApiRoot
    = -- | The REST API: @/api/v1@ on Forgejo, @api.github.com@ on GitHub.
      RestRoot
    | -- | Forgejo's package registry, @/api/packages@.
      PackagesRoot
    | -- | GitHub's upload host, @uploads.github.com@ (release assets).
      UploadsRoot
    | -- | GitHub's GraphQL endpoint, @api.github.com/graphql@.
      GraphQLRoot
    deriving stock (Eq, Show, Bounded, Enum)


-- | A path under the REST API from its segments, such as
-- @["repos", "larpcity", "larp"]@.
apiPath :: [Text] -> ApiPath
apiPath = ApiPath RestRoot


-- | A path under @/api/packages@ from its segments, such as
-- @["owner", "generic", "name", "version", "file.zip"]@.
packagesPath :: [Text] -> ApiPath
packagesPath = ApiPath PackagesRoot


-- | A path on GitHub's upload host, such as
-- @["repos", "owner", "name", "releases", "1", "assets"]@.
uploadsPath :: [Text] -> ApiPath
uploadsPath = ApiPath UploadsRoot


-- | GitHub's GraphQL endpoint.
graphqlPath :: ApiPath
graphqlPath = ApiPath GraphQLRoot []


-- | The root a path is under.
apiPathRoot :: ApiPath -> ApiRoot
apiPathRoot (ApiPath root _) = root


-- | The path's segments below its root.
apiPathPieces :: ApiPath -> [Text]
apiPathPieces (ApiPath _ segments) = segments


-- | @/repos/larpcity/larp@ for a path under the REST API;
-- @/api/packages/...@ under the registry's root, @uploads:/repos/...@ on
-- the upload host, @/graphql@ for GraphQL.
renderApiPath :: ApiPath -> Text
renderApiPath (ApiPath root segments) = prefix <> T.concat (map ("/" <>) segments)
  where
    prefix = case root of
        RestRoot -> ""
        PackagesRoot -> "/api/packages"
        UploadsRoot -> "uploads:"
        GraphQLRoot -> "/graphql"
