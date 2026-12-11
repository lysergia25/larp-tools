{- | The forge token and where it comes from. 'Token' has no 'Show', 'Eq'
or JSON instance and no accessor. It has two uses: 'authorization', a
request header that req redacts when a request is shown, and 'gitAuth',
the header a git push to a Forgejo host sends ('GitAuth', with no
instances either, reaches git only through 'gitAuthEnvironment', the
push's environment). So the token cannot reach output, logs, argv or
error text by accident.

A host's 'TokenSource' is exactly one of an environment variable (looked
for in this process's environment or @~/.zshrc.local@) or the GitHub CLI's
stored login (@gh auth token@), read once, in memory only.
-}
module LarpTools.Config.Token
    ( Token
    , tokenFromBytes
    , authorization
    , GitAuth
    , gitAuth
    , gitAuthEnvironment
    , TokenSource (..)
    , GhAccount (..)
    , EnvVar (..)
    , TokenOrigin (..)
    , renderTokenOrigin
    , sourceVariables
    , readToken
    , readGhToken
    , TokenFound (..)
    , describeTokenFound
    , TokenError (..)
    , describeTokenError
    ) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Network.HTTP.Req (Option, headerRedacted)
import System.Environment (getEnvironment, lookupEnv)
import System.Exit (ExitCode (..))
import System.Process.Typed (nullStream, proc, readProcessStdout, setEnv, setStderr, setStdin)

import Data.ByteString qualified as BS
import Data.ByteString.Base64 qualified as Base64
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.IOProblem (describeIOProblem, ioProblem)


-- | A forge API token.
newtype Token = Token ByteString


-- | Wrap token bytes read elsewhere (tests, mostly).
tokenFromBytes :: ByteString -> Token
tokenFromBytes = Token


-- | The @Authorization@ header that carries the token, redacted from every
-- shown request: @token@ for Forgejo, @Bearer@ for GitHub (which takes
-- both; Bearer is the form it documents for every token).
authorization :: ForgeKind -> Token -> Option scheme
authorization kind (Token t) = headerRedacted "Authorization" (scheme <> " " <> t)
  where
    scheme = case kind of
        Forgejo -> "token"
        GitHub -> "Bearer"


-- | What a git push to the forge sends: an @Authorization: Basic@ header
-- (the user and the token) for URLs under the forge's web root.
data GitAuth = GitAuth Text ByteString


-- | The push credentials for a forge (its web root, no trailing slash)
-- and the user the token belongs to.
gitAuth :: Text -> Text -> Token -> GitAuth
gitAuth root user (Token t) = GitAuth root $ "Authorization: Basic " <> Base64.encode (TE.encodeUtf8 user <> ":" <> t)


-- | The variables that give git the header for the forge's URLs only
-- (@http.<root>/.extraHeader@), for a push's environment, never argv.
gitAuthEnvironment :: GitAuth -> [(String, String)]
gitAuthEnvironment (GitAuth root header) =
    [ ("GIT_CONFIG_COUNT", "1")
    , ("GIT_CONFIG_KEY_0", "http." <> T.unpack root <> "/.extraHeader")
    , ("GIT_CONFIG_VALUE_0", T.unpack $ TE.decodeLatin1 header)
    ]


-- | Where a host's token comes from: one place, never two.
data TokenSource
    = -- | A variable, looked for in the origins in order.
      FromEnvVar EnvVar (NonEmpty TokenOrigin)
    | -- | The GitHub CLI's stored token for an account.
      FromGh GhAccount
    deriving stock (Eq, Show)


-- | An account the GitHub CLI is logged in to.
data GhAccount = GhAccount
    { hostname :: Text
    -- ^ The host gh knows the login under, such as @github.com@.
    , user :: Text
    -- ^ The account's login.
    }
    deriving stock (Eq, Show)


-- | The variables that may hold the source's token, which programs the
-- tool starts (git) run without.
sourceVariables :: TokenSource -> [EnvVar]
sourceVariables = \case
    FromEnvVar var _ -> [var]
    FromGh _ -> map EnvVar ghTokenVariables


-- | The variables gh would take a token from before its stored login;
-- 'readGhToken' runs gh without them, so the token is the configured
-- account's.
ghTokenVariables :: [Text]
ghTokenVariables = ["GH_TOKEN", "GITHUB_TOKEN", "GH_ENTERPRISE_TOKEN", "GITHUB_ENTERPRISE_TOKEN"]


-- | The name of an environment variable, such as @LARP_TOKEN@.
newtype EnvVar = EnvVar {unEnvVar :: Text}
    deriving stock (Eq, Show)


-- | Where to look for the token's variable.
data TokenOrigin
    = -- | This process's environment.
      FromEnv
    | -- | The variable as @~/.zshrc.local@ exports it, read by zsh itself
      -- (no parser of ours): for when the tool runs outside that shell.
      FromZshrcLocal
    deriving stock (Eq, Show, Bounded, Enum)


-- | The config's spelling: @env@ or @zshrc-local@.
renderTokenOrigin :: TokenOrigin -> Text
renderTokenOrigin = \case
    FromEnv -> "env"
    FromZshrcLocal -> "zshrc-local"


-- | Why no token was read, per origin tried.
data TokenError
    = -- | The variable is unset or empty there.
      TokenUnset TokenOrigin EnvVar
    | -- | zsh could not source @~/.zshrc.local@; its exit code. Its stderr
      -- is not kept, in case it echoes a secret.
      ZshrcFailed Int
    | -- | zsh could not be started.
      ZshUnavailable Text
    | -- | gh could not be started (not installed, say): why.
      GhUnavailable Text
    | -- | gh has no token for the account (not logged in to it): its exit
      -- code. Its stderr is not kept.
      GhNoToken GhAccount Int
    deriving stock (Eq, Show)


-- | Where a token was found; never the token.
data TokenFound
    = FoundInEnv EnvVar TokenOrigin
    | FoundInGh GhAccount
    deriving stock (Eq, Show)


-- | The token from its source, and where it was found; otherwise every
-- reason it was not.
readToken :: TokenSource -> IO (Either (NonEmpty TokenError) (Token, TokenFound))
readToken = \case
    FromEnvVar var origins -> fmap (fmap (FoundInEnv var)) <$> readEnvToken var origins
    FromGh account -> either (Left . (:| [])) (\t -> Right (t, FoundInGh account)) <$> readGhToken "gh" account


-- | Ask gh (the program given, @gh@ but for tests) for the account's
-- token: @gh auth token --hostname H --user U@, with an argv and no shell,
-- no input and no prompt, and without the variables gh would prefer to
-- its stored login. The token comes back on stdout only; stderr is not
-- kept.
readGhToken :: FilePath -> GhAccount -> IO (Either TokenError Token)
readGhToken program account = do
    environment <- getEnvironment
    let kept = [(k, v) | (k, v) <- environment, T.pack k `notElem` ghTokenVariables, k /= "GH_PROMPT_DISABLED"]
    result <-
        try
            . readProcessStdout
            . setStdin nullStream
            . setStderr nullStream
            . setEnv (("GH_PROMPT_DISABLED", "1") : kept)
            $ proc program ["auth", "token", "--hostname", T.unpack account.hostname, "--user", T.unpack account.user]
    pure $ case result of
        Left (e :: IOException) -> Left $ GhUnavailable $ describeIOProblem (ioProblem e)
        Right (ExitSuccess, out)
            | token <- BS.dropWhileEnd (`elem` [10, 13]) (LBS.toStrict out)
            , not (BS.null token) ->
                Right $ Token token
            | otherwise -> Left $ GhNoToken account 0
        Right (ExitFailure n, _) -> Left $ GhNoToken account n


-- | Try each origin in order; the first non-empty value wins, along with
-- where it came from. Otherwise every origin's reason.
readEnvToken :: EnvVar -> NonEmpty TokenOrigin -> IO (Either (NonEmpty TokenError) (Token, TokenOrigin))
readEnvToken var (first :| rest) =
    fromOrigin first >>= \case
        Right token -> pure $ Right (token, first)
        Left err -> case rest of
            [] -> pure $ Left (err :| [])
            next : later ->
                readEnvToken var (next :| later) >>= \case
                    Right found -> pure $ Right found
                    Left errs -> pure $ Left (err :| toListNE errs)
  where
    toListNE (x :| xs) = x : xs
    fromOrigin origin = case origin of
        FromEnv -> nonEmpty origin . fmap (TE.encodeUtf8 . T.pack) <$> lookupEnv (T.unpack var.unEnvVar)
        FromZshrcLocal -> fromZshrc
    nonEmpty origin = \case
        Just v | not (BS.null v) -> Right $ Token v
        _ -> Left $ TokenUnset origin var
    -- The variable's name is an argument, not part of the script; @(P)@ is
    -- zsh's indirect expansion. The value comes back on stdout only.
    fromZshrc = do
        result <-
            try
                . readProcessStdout
                . setStdin nullStream
                . setStderr nullStream
                $ proc
                    "zsh"
                    [ "-c"
                    , "source \"$HOME/.zshrc.local\" >/dev/null && printf %s \"${(P)1}\""
                    , "zsh"
                    , T.unpack var.unEnvVar
                    ]
        pure $ case result of
            Left (e :: IOException) -> Left $ ZshUnavailable $ describeIOProblem (ioProblem e)
            Right (ExitSuccess, out) -> nonEmpty FromZshrcLocal $ Just $ LBS.toStrict out
            Right (ExitFailure n, _) -> Left $ ZshrcFailed n


-- | One line for a person; never includes the token.
describeTokenError :: TokenError -> Text
describeTokenError = \case
    TokenUnset origin var -> var.unEnvVar <> " is unset or empty (" <> renderTokenOrigin origin <> ")"
    ZshrcFailed code -> "zsh could not source ~/.zshrc.local (exit " <> T.pack (show code) <> ")"
    ZshUnavailable why -> "zsh could not be started: " <> why
    GhUnavailable why -> "gh (the GitHub CLI) could not be started: " <> why <> "; install it, then run gh auth login"
    GhNoToken account code ->
        "gh has no token for "
            <> account.user
            <> " on "
            <> account.hostname
            <> " (gh auth token exit "
            <> T.pack (show code)
            <> "): run gh auth login --hostname "
            <> account.hostname
            <> " and log in as "
            <> account.user


-- | Where the token was found, for a person; never the token.
describeTokenFound :: TokenFound -> Text
describeTokenFound = \case
    FoundInEnv var origin -> var.unEnvVar <> " found (" <> renderTokenOrigin origin <> "; not shown)"
    FoundInGh account -> "gh's token for " <> account.user <> " on " <> account.hostname <> " (not shown)"
