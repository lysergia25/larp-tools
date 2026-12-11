{- | The one place a forge command's effects get their real interpreters:
a client for the host (with its token when there is one, required for a
command that writes), and every read effect, files, git and the log over
it. A command asks only for the effects it uses; running it here gives it
no more than its own constraints allow. Writes stay with each command,
which picks the sending or the refusing interpreter.
-}
module Console.LarpTools.Stack
    ( ForgeStack
    , runForge
    , hostToken
    , readClient
    , writeClient
    , clientFor
    ) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Effectful (Eff, IOE, runEff)

import Data.Text qualified as T

import Console.LarpTools.Exit (usageError)
import LarpTools.Config (HostConfig (..), spacingSeconds)
import LarpTools.Config.Token (Token, TokenError, TokenFound, describeTokenError, readToken, sourceVariables)
import LarpTools.Files (Files, runFilesIO)
import LarpTools.Forge.Effect.Downloads (Downloads, runDownloadsHttp)
import LarpTools.Forge.Effect.Issues (Issues, runIssuesHttp)
import LarpTools.Forge.Effect.Packages (Packages, runPackagesHttp)
import LarpTools.Forge.Effect.Pulls (Pulls, runPullsHttp)
import LarpTools.Forge.Effect.Refs (Refs, runRefsHttp)
import LarpTools.Forge.Effect.Releases (Releases, runReleasesHttp)
import LarpTools.Forge.Effect.Reviews (Reviews, runReviewsHttp)
import LarpTools.Forge.Effect.Server (Server, runServerHttp)
import LarpTools.Forge.Effect.Timeline (Timeline, runTimelineHttp)
import LarpTools.Forge.Http (Client, ClientSettings (..), newClient, systemClock)
import LarpTools.Forge.Http.Retry (defaultRetryPolicy)
import LarpTools.Git (Git, runGitProcess)
import LarpTools.Log (Log, Verbosity, runLogStderr)


-- | Every read effect of the forge, the local files and git, the log.
type ForgeStack = '[Server, Pulls, Issues, Timeline, Reviews, Refs, Releases, Packages, Downloads, Files, Git, Log, IOE]


-- | Run a command's effects on the host through the client. Git runs
-- without the host's token variables in its environment.
runForge :: Verbosity -> HostConfig -> Client -> Eff ForgeStack a -> IO a
runForge verbosity host client =
    runEff
        . runLogStderr verbosity
        . runGitProcess (sourceVariables host.tokenSource)
        . runFilesIO
        . runDownloadsHttp client
        . runPackagesHttp client
        . runReleasesHttp client
        . runRefsHttp client
        . runReviewsHttp client
        . runTimelineHttp client
        . runIssuesHttp client
        . runPullsHttp client
        . runServerHttp client


-- | The host's token, from where its config says to look (an
-- environment variable, or gh). Each runner reads it once.
hostToken :: HostConfig -> IO (Either (NonEmpty TokenError) (Token, TokenFound))
hostToken host = readToken host.tokenSource


-- | A client for a command that only reads: with the token if there is
-- one.
readClient :: HostConfig -> IO Client
readClient host = hostToken host >>= clientFor host . either (const Nothing) (Just . fst)


-- | A client for a command that writes: the token is required unless the
-- run is dry (a dry run reads with it if there is one). The name prefixes
-- the error.
writeClient :: Text -> Bool -> HostConfig -> IO Client
writeClient name dryRun host =
    hostToken host >>= \case
        Right (t, _) -> clientFor host $ Just t
        Left _ | dryRun -> clientFor host Nothing
        Left errs -> usageError $ name <> ": no token: " <> T.intercalate "; " (map describeTokenError $ toList errs)


-- | A real client for a host.
clientFor :: HostConfig -> Maybe Token -> IO Client
clientFor host token =
    newClient
        ClientSettings
            { hostId = host.hostId
            , forge = host.forge
            , baseUrl = host.baseUrl
            , userAgent = host.userAgent
            , token
            , spacing = spacingSeconds host.spacing
            , clock = systemClock
            , retryPolicy = defaultRetryPolicy
            }
