{- | The forge token. 'Token' has no 'Show', 'Eq' or JSON instance and no
accessor: its only use is 'authorization', a request header that req
redacts when a request is shown, so the token cannot reach output, logs
or error text by accident.
-}
module LarpTools.Config.Token
    ( Token
    , tokenFromBytes
    , authorization
    , EnvVar (..)
    , TokenOrigin (..)
    , renderTokenOrigin
    , readToken
    , TokenError (..)
    , describeTokenError
    ) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Network.HTTP.Req (Option, headerRedacted)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.Process.Typed (nullStream, proc, readProcessStdout, setStderr, setStdin)

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE


-- | A forge API token.
newtype Token = Token ByteString


-- | Wrap token bytes read elsewhere (tests, mostly).
tokenFromBytes :: ByteString -> Token
tokenFromBytes = Token


-- | The @Authorization@ header that carries the token, redacted from every
-- shown request.
authorization :: Token -> Option scheme
authorization (Token t) = headerRedacted "Authorization" ("token " <> t)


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
    deriving stock (Eq, Show)


-- | Try each origin in order; the first non-empty value wins, along with
-- where it came from. Otherwise every origin's reason.
readToken :: EnvVar -> NonEmpty TokenOrigin -> IO (Either (NonEmpty TokenError) (Token, TokenOrigin))
readToken var (first :| rest) =
    fromOrigin first >>= \case
        Right token -> pure $ Right (token, first)
        Left err -> case rest of
            [] -> pure $ Left (err :| [])
            next : later ->
                readToken var (next :| later) >>= \case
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
            Left (e :: IOException) -> Left $ ZshUnavailable $ T.pack $ show e
            Right (ExitSuccess, out) -> nonEmpty FromZshrcLocal $ Just $ LBS.toStrict out
            Right (ExitFailure n, _) -> Left $ ZshrcFailed n


-- | One line for a person; never includes the token.
describeTokenError :: TokenError -> Text
describeTokenError = \case
    TokenUnset origin var -> var.unEnvVar <> " is unset or empty (" <> renderTokenOrigin origin <> ")"
    ZshrcFailed code -> "zsh could not source ~/.zshrc.local (exit " <> T.pack (show code) <> ")"
    ZshUnavailable why -> "zsh could not be started: " <> why
