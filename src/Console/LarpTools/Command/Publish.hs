{- | @larp-tools publish@ on the host's fork: the settings from the
config's @[publish]@ table, the host and the flags; then the step. A dry
run cannot push, write a release or upload a package (every write
interpreter refuses).
-}
module Console.LarpTools.Command.Publish
    ( run
    ) where

import Control.Applicative ((<|>))
import Data.Foldable (for_)
import Data.Time (getCurrentTime)
import Data.Version (showVersion)
import Effectful (Eff, IOE, (:>))
import Paths_larp_tools (version)
import System.Directory (getCurrentDirectory)
import System.FilePath ((</>))

import Data.Text qualified as T

import Console.LarpTools.Exit (failCommand, usageError)
import Console.LarpTools.Print (putStyled)
import Console.LarpTools.Setup (HostRun (..), forHost, loadReleaseSpec)
import Console.LarpTools.Stack (clientFor, hostToken, runForge)
import LarpTools.Archive (runArchiveProcess)
import LarpTools.Cli.Types (Common, PublishOptions (..))
import LarpTools.Config (Config (..), HostConfig (..), PublishConfig (..), Repos (..))
import LarpTools.Config.Token (gitAuth, sourceVariables)
import LarpTools.Forge.Effect.PackageWrites (PackageWrites, runPackageWritesHttp, runPackageWritesRefused)
import LarpTools.Forge.Effect.RefWrites (RefWrites, runRefWritesHttp, runRefWritesRefused)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites, runReleaseWritesHttp, runReleaseWritesRefused)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Types (HostId (..), Login (..), renderBaseUrl)
import LarpTools.Log (Log)
import LarpTools.Publish (PublishFlags (..), PublishInput (..), PublishSettings (..), describePublishError, publishExitCode, runPublish)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Repo (Pushes (..), runRepoProcess, runRepoWritesProcess)
import LarpTools.Styled (styledLines)


-- | Run a @publish@ step (or all) on the selected host.
run :: Common -> PublishOptions -> IO ()
run common options = do
    setting <- forHost common
    let host = setting.host
    pc <- maybe (usageError "publish: the config has no [publish] table (see config.example.toml)") pure setting.config.publish
    remote <- maybe (usageError $ "publish: host " <> host.hostId.unHostId <> " has no fork-remote (the local checkout's git remote of its fork)") pure host.forkRemote
    spec <- loadReleaseSpec "publish: "
    cwd <- getCurrentDirectory
    out <- case options.out <|> pc.out of
        Just dir -> pure $ cwd </> dir
        Nothing -> usageError "publish: give --out DIR or [publish] out"
    found <- hostToken host
    let token = either (const Nothing) (Just . fst) found
        web = T.dropWhileEnd (== '/') $ renderBaseUrl host.baseUrl
        settings =
            PublishSettings
                { site = Site {forge = host.forge, web, upstream = host.repos.upstream, fork = host.repos.fork, shift = host.numberShift}
                , baseUrl = host.baseUrl
                , hostId = host.hostId
                , agent = host.userAgent
                , gitUser = host.gitUser
                , forkRemote = remote
                , pushAuth = case host.forge of
                    Forgejo -> gitAuth web host.gitUser.unLogin <$> token
                    -- Pushes to GitHub go over ssh; the token never reaches git.
                    GitHub -> Nothing
                , repo = pc.checkout
                , out
                , listFile = maybe pc.playList (cwd </>) options.list
                , templateFile = pc.installTemplate
                , switchesFile = pc.switches
                , playDir = (cwd </>) <$> (options.play <|> pc.playedInstall)
                , playBranch = pc.playBranch
                , owner = pc.branchOwner
                , terms = pc.publicTextTerms
                , baseZip = (cwd </>) <$> options.baseZip
                , toolVersion = T.pack $ showVersion version
                , spec
                }
    client <- clientFor host token
    now <- getCurrentTime
    let input =
            PublishInput
                { step = options.step
                , flags =
                    PublishFlags
                        { unplayed = options.unplayed
                        , update = options.update
                        , lead = (cwd </>) <$> options.lead
                        , time = options.snapshotTime
                        , dryRun = options.dryRun
                        , tester = options.tester
                        }
                , settings
                , now
                }
        pushes = if options.dryRun then PushesRefused else PushesSent
        releaseWrites :: (IOE :> es, Log :> es) => Eff (ReleaseWrites : es) a -> Eff es a
        releaseWrites = if options.dryRun then runReleaseWritesRefused else runReleaseWritesHttp client
        packageWrites :: (IOE :> es, Log :> es) => Eff (PackageWrites : es) a -> Eff es a
        packageWrites = if options.dryRun then runPackageWritesRefused else runPackageWritesHttp client
        refWrites :: (IOE :> es, Log :> es) => Eff (RefWrites : es) a -> Eff es a
        refWrites = if options.dryRun then runRefWritesRefused else runRefWritesHttp client
    (printed, failure) <-
        runForge setting.verbosity host client
            . runArchiveProcess
            . runRepoWritesProcess pushes pc.checkout (sourceVariables host.tokenSource)
            . runRepoProcess pc.checkout (sourceVariables host.tokenSource)
            . releaseWrites
            . packageWrites
            . refWrites
            $ runPublish input
    putStyled common $ styledLines printed
    for_ failure $ \e -> failCommand "publish" (describePublishError settings e) (publishExitCode e)
