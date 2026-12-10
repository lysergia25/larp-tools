{-# LANGUAGE TypeFamilies #-}

{- | Asking a git remote about itself, through the @git@ program. Git runs
without the token's variable in its environment and never prompts, so a
remote that wants credentials fails instead of waiting for a person.
-}
module LarpTools.Git
    ( Git (..)
    , remoteHead
    , runGitProcess
    , GitFailure (..)
    , describeGitFailure
    ) where

import Control.Exception (IOException, try)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process.Typed (nullStream, proc, readProcess, setEnv, setStdin)

import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Config.Token (EnvVar (..))
import LarpTools.Forge.Types (Sha, mkSha)


-- | The git operations.
data Git :: Effect where
    RemoteHead :: Text -> Git m (Either GitFailure Sha)


type instance DispatchOf Git = Dynamic


-- | The commit a remote's @HEAD@ points at, by its URL.
remoteHead :: (Git :> es) => Text -> Eff es (Either GitFailure Sha)
remoteHead = send . RemoteHead


-- | Why git gave no answer.
data GitFailure
    = -- | git could not be started.
      GitUnavailable Text
    | -- | git exited non-zero: its code and the last line it wrote to stderr.
      GitFailed Int Text
    | -- | git's output was not a commit id and @HEAD@.
      GitOutputUnexpected Text
    deriving stock (Eq, Show)


-- | One line for a person.
describeGitFailure :: GitFailure -> Text
describeGitFailure = \case
    GitUnavailable why -> "git could not be started: " <> why
    GitFailed code line -> "git exited " <> T.pack (show code) <> ": " <> line
    GitOutputUnexpected out -> "git printed something unexpected: " <> out


-- | Run @git ls-remote@, with the given variables (the token's) removed
-- from its environment.
runGitProcess :: (IOE :> es) => [EnvVar] -> Eff (Git : es) a -> Eff es a
runGitProcess withheld = interpret_ $ \case
    RemoteHead url -> liftIO $ do
        env <- getEnvironment
        let kept = filter ((`notElem` names) . fst) env
            names = "GIT_TERMINAL_PROMPT" : map (T.unpack . (.unEnvVar)) withheld
        result <-
            try
                . readProcess
                . setStdin nullStream
                . setEnv (("GIT_TERMINAL_PROMPT", "0") : kept)
                $ proc "git" ["ls-remote", "--exit-code", T.unpack url, "HEAD"]
        pure $ case result of
            Left (e :: IOException) -> Left $ GitUnavailable $ T.pack $ show e
            Right (ExitFailure code, _, err) -> Left $ GitFailed code $ lastLine err
            Right (ExitSuccess, out, _) -> case T.words (text out) of
                [sha, "HEAD"] -> either (const $ Left $ GitOutputUnexpected $ text out) Right $ mkSha sha
                _ -> Left $ GitOutputUnexpected $ text out
  where
    text = TE.decodeUtf8With TE.lenientDecode . LBS.toStrict
    lastLine out = case reverse $ filter (not . T.null) $ T.lines $ text out of
        line : _ -> line
        [] -> "(no message)"
