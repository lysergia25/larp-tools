{-# LANGUAGE TypeFamilies #-}

{- | Asking git, through the @git@ program: a remote about itself, and a
local repository about how two commits relate. Git runs without the
token's variable in its environment and never prompts, so a remote that
wants credentials fails instead of waiting for a person. Nothing here
writes to a repository.
-}
module LarpTools.Git
    ( Git (..)
    , remoteHead
    , isAncestor
    , sameTreeOutside
    , runGitProcess
    , GitFailure (..)
    , describeGitFailure
    ) where

import Control.Exception (IOException, try)
import Data.Functor ((<&>))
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
import LarpTools.Forge.Types (Sha, mkSha, renderSha)
import LarpTools.IOProblem (describeIOProblem, ioProblem)


-- | The git operations.
data Git :: Effect where
    RemoteHead :: Text -> Git m (Either GitFailure Sha)
    IsAncestor :: FilePath -> Sha -> Sha -> Git m (Either GitFailure Bool)
    SameTreeOutside :: FilePath -> Sha -> Sha -> [Text] -> Git m (Either GitFailure Bool)


type instance DispatchOf Git = Dynamic


-- | The commit a remote's @HEAD@ points at, by its URL.
remoteHead :: (Git :> es) => Text -> Eff es (Either GitFailure Sha)
remoteHead = send . RemoteHead


-- | Whether the first commit is the second or one of its ancestors, in a
-- local repository. A commit the repository does not have is a failure.
isAncestor :: (Git :> es) => FilePath -> Sha -> Sha -> Eff es (Either GitFailure Bool)
isAncestor repo older newer = send $ IsAncestor repo older newer


-- | Whether two commits' trees are the same outside the given paths (each
-- relative to the repository's top), in a local repository.
sameTreeOutside :: (Git :> es) => FilePath -> Sha -> Sha -> [Text] -> Eff es (Either GitFailure Bool)
sameTreeOutside repo a b outside = send $ SameTreeOutside repo a b outside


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


-- | Run @git@, with the given variables (the token's) removed from its
-- environment.
runGitProcess :: (IOE :> es) => [EnvVar] -> Eff (Git : es) a -> Eff es a
runGitProcess withheld = interpret_ $ \case
    RemoteHead url ->
        liftIO $
            git ["ls-remote", "--exit-code", T.unpack url, "HEAD"] <&> \case
                Left failure -> Left failure
                Right (ExitFailure code, _, err) -> Left $ GitFailed code $ lastLine err
                Right (ExitSuccess, out, _) -> case T.words (text out) of
                    [sha, "HEAD"] -> either (const $ Left $ GitOutputUnexpected $ text out) Right $ mkSha sha
                    _ -> Left $ GitOutputUnexpected $ text out
    IsAncestor repo older newer ->
        liftIO $ yesNo <$> git ["-C", repo, "merge-base", "--is-ancestor", commit older, commit newer]
    SameTreeOutside repo a b outside ->
        liftIO $
            yesNo
                <$> git
                    ( ["-C", repo, "diff", "--quiet", "--no-ext-diff", commit a, commit b, "--", "."]
                        <> [":(exclude)" <> T.unpack path | path <- outside]
                    )
  where
    git args = do
        env <- getEnvironment
        let kept = filter ((`notElem` names) . fst) env
            names = "GIT_TERMINAL_PROMPT" : map (T.unpack . (.unEnvVar)) withheld
        either (\(e :: IOException) -> Left $ GitUnavailable $ describeIOProblem (ioProblem e)) Right
            <$> try (readProcess . setStdin nullStream . setEnv (("GIT_TERMINAL_PROMPT", "0") : kept) $ proc "git" args)
    -- Exit 0 yes, 1 no (both commands' documented answers); anything else
    -- (a missing commit is 128) is a failure.
    yesNo = \case
        Left failure -> Left failure
        Right (ExitSuccess, _, _) -> Right True
        Right (ExitFailure 1, _, _) -> Right False
        Right (ExitFailure code, _, err) -> Left $ GitFailed code $ lastLine err
    commit = T.unpack . renderSha
    text = TE.decodeUtf8With TE.lenientDecode . LBS.toStrict
    lastLine out = case reverse $ filter (not . T.null) $ T.lines $ text out of
        line : _ -> line
        [] -> "(no message)"
