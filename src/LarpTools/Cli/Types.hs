{- | What the command line says, as types: the command and its options,
and the options every command shares. "LarpTools.Cli" parses into them;
the commands' runners read them.
-}
module LarpTools.Cli.Types
    ( Invocation (..)
    , Common (..)
    , Command (..)
    , DoctorScope (..)
    , WatchOptions (..)
    , WatchWait (..)
    , ReviewPostOptions (..)
    , FetchBaseOptions (..)
    , ReleaseAction (..)
    , ReleaseOptions (..)
    , PullOpenOptions (..)
    , PullReadyOptions (..)
    , CommentOptions (..)
    , ReviewRequestOptions (..)
    , ReviewDismissOptions (..)
    , PublishOptions (..)
    , PackageAction (..)
    , LogRemovalOptions (..)
    , ShaderInfoOptions (..)
    , MutateOptions (..)
    , Parsed (..)
    ) where

import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

import LarpTools.Colour.Choice (ColourChoice)
import LarpTools.Cpu.CoreChoice (CoreChoice)
import LarpTools.Forge.Package (PackageVersion)
import LarpTools.Forge.Release (ReleaseId)
import LarpTools.Forge.Review (ReviewEvent, ReviewId)
import LarpTools.Forge.Types (BranchName, ForgeNumber, HostId, Login, RepoRef, Sha, ShaPrefix, Tag)
import LarpTools.Log (Verbosity)
import LarpTools.Publish.PlayList (Stamp)
import LarpTools.Publish.Step (Step)
import LarpTools.Publish.Tester (TesterName)
import LarpTools.Release.AssetKind (AssetKind)
import LarpTools.Shader.Selection (Selection)
import LarpTools.Shader.Settings (SettingsSpec)
import LarpTools.Watch.Wake (Wake)


-- | What to run, and the options every command shares.
data Invocation = Invocation
    { common :: Common
    , command :: Command
    }
    deriving stock (Eq, Show)


-- | The options every command takes.
data Common = Common
    { configFile :: Maybe FilePath
    -- ^ Instead of the default config path.
    , selectedHost :: Maybe HostId
    -- ^ Instead of the config's default host.
    , verbosity :: Verbosity
    , colour :: ColourChoice
    -- ^ Whether the report on stdout is coloured.
    }
    deriving stock (Eq, Show)


-- | The commands.
data Command
    = -- | Check config, token, git and the API, and report a challenge.
      Doctor DoctorScope
    | -- | Report what is new on the pull requests we follow.
      Watch WatchOptions
    | -- | Post a review, checked before and read back after.
      ReviewPost ReviewPostOptions
    | -- | Download and verify upstream's official zips of a release.
      FetchBase FetchBaseOptions
    | -- | Create, update or read back our release on the fork.
      Release ReleaseAction ReleaseOptions
    | -- | Open a pull request from a branch of the fork.
      PullOpen PullOpenOptions
    | -- | Turn a draft of ours into a ready pull request.
      PullReady PullReadyOptions
    | -- | Comment in a thread's conversation.
      CommentPost CommentOptions
    | -- | Ask users to review a pull request.
      ReviewRequest ReviewRequestOptions
    | -- | Dismiss a review on one of our pull requests.
      ReviewDismiss ReviewDismissOptions
    | -- | Publish a play build as a release on the fork, by steps.
      Publish PublishOptions
    | -- | List or remove test builds in the fork owner's registry.
      Package PackageAction
    | -- | Read the device removals in a play log (no config, no forge).
      LogRemoval LogRemovalOptions
    | -- | What a revision's translator makes of shader programs (no forge).
      ShaderInfo ShaderInfoOptions
    | -- | Run a mutation plan: do the tests catch each fault? (no forge).
      Mutate MutateOptions
    deriving stock (Eq, Show)


-- | Which hosts @doctor@ checks.
data DoctorScope
    = -- | The one the run uses: @--host@, or the default.
      SelectedHost
    | -- | Every configured host.
      AllHosts
    deriving stock (Eq, Show)


-- | @watch@'s options.
data WatchOptions = WatchOptions
    { wait :: Maybe WatchWait
    -- ^ Check again and again until there is news.
    , watchlistFile :: Maybe FilePath
    -- ^ Others' threads to follow (see 'LarpTools.Watch.parseWatchlist').
    , sinceTime :: Maybe UTCTime
    -- ^ Look back to this time instead of the last check's start.
    , extra :: [ForgeNumber]
    -- ^ More threads to follow, this run only.
    }
    deriving stock (Eq, Show)


-- | How @watch --wait@ checks again.
data WatchWait = WatchWait
    { seconds :: Natural
    -- ^ Between checks.
    , wake :: Wake
    -- ^ Which news ends the wait.
    }
    deriving stock (Eq, Show)


-- | @review post@'s options: post-review.sh's arguments, in its order.
data ReviewPostOptions = ReviewPostOptions
    { number :: ForgeNumber
    , event :: ReviewEvent
    , expectedHead :: ShaPrefix
    , bodyFile :: FilePath
    , commentsFile :: Maybe FilePath
    , seenAfter :: Maybe UTCTime
    , dryRun :: Bool
    , allow :: Maybe Text
    -- ^ A configured privacy term to let through, spelled as configured.
    }
    deriving stock (Eq, Show)


-- | @fetch-base@'s options.
data FetchBaseOptions = FetchBaseOptions
    { tag :: Tag
    , into :: FilePath
    , kinds :: NonEmpty AssetKind
    -- ^ Both kinds unless @--only@ names one.
    , upstreamGuard :: Maybe RepoRef
    -- ^ @--upstream@: the host's upstream must be this repository.
    }
    deriving stock (Eq, Show)


-- | Which @release@ command, with what only it takes.
data ReleaseAction
    = -- | Create the release; the forge makes the tag at this branch.
      CreateAction BranchName
    | -- | Update the release: the branch at the new inputs commit, the
      -- local repository for the git checks, the release id expected.
      UpdateAction BranchName FilePath (Maybe ReleaseId)
    | -- | Read back only.
      VerifyAction
    deriving stock (Eq, Show)


-- | The options every @release@ command takes.
data ReleaseOptions = ReleaseOptions
    { tag :: Tag
    , title :: Text
    , bodyFile :: FilePath
    , zipFile :: FilePath
    , commit :: Sha
    , forkGuard :: Maybe RepoRef
    -- ^ @--fork@: the host's fork must be this repository.
    }
    deriving stock (Eq, Show)


-- | @pr open@'s options.
data PullOpenOptions = PullOpenOptions
    { headBranch :: BranchName
    -- ^ A branch of the host's fork.
    , commit :: Sha
    -- ^ The branch must be at this commit.
    , base :: BranchName
    -- ^ A branch of the host's upstream.
    , title :: Text
    , bodyFile :: FilePath
    , draft :: Bool
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | @pr ready@'s options.
data PullReadyOptions = PullReadyOptions
    { number :: ForgeNumber
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | @comment@'s options.
data CommentOptions = CommentOptions
    { number :: ForgeNumber
    , bodyFile :: FilePath
    , seenAfter :: Maybe UTCTime
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | @review request@'s options.
data ReviewRequestOptions = ReviewRequestOptions
    { number :: ForgeNumber
    , users :: NonEmpty Login
    , dismissedByPush :: Bool
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | @review dismiss@'s options.
data ReviewDismissOptions = ReviewDismissOptions
    { number :: ForgeNumber
    , review :: ReviewId
    , messageFile :: FilePath
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | @publish@'s options.
data PublishOptions = PublishOptions
    { step :: Step
    , unplayed :: Bool
    , update :: Bool
    , lead :: Maybe FilePath
    , snapshotTime :: Maybe Stamp
    , out :: Maybe FilePath
    -- ^ Instead of the config's @[publish] out@.
    , play :: Maybe FilePath
    -- ^ The played install, instead of the config's.
    , list :: Maybe FilePath
    -- ^ The play list, instead of the config's.
    , baseZip :: Maybe FilePath
    , dryRun :: Bool
    , tester :: Maybe TesterName
    -- ^ A test build of the install, uploaded instead of released.
    }
    deriving stock (Eq, Show)


-- | Which @package@ command.
data PackageAction
    = -- | The test builds and the quota.
      PackageList
    | -- | Delete a test build's version; dry, only check it is there.
      PackageRemove PackageVersion Bool
    deriving stock (Eq, Show)


-- | @log removal@'s options.
data LogRemovalOptions = LogRemovalOptions
    { playLog :: FilePath
    , json :: Bool
    -- ^ The typed result as JSON instead of text.
    , beforeSeconds :: Natural
    -- ^ How far before the stop the card times reach.
    }
    deriving stock (Eq, Show)


-- | @shader info@'s options.
data ShaderInfoOptions = ShaderInfoOptions
    { rev :: Maybe Text
    -- ^ The revision to translate with (default @HEAD@).
    , base :: Maybe Text
    -- ^ A revision to compare its translations with.
    , selection :: Selection
    , settings :: SettingsSpec
    , json :: Bool
    , cores :: Maybe CoreChoice
    -- ^ Instead of the config's @[cpu] default@.
    , repo :: Maybe FilePath
    -- ^ The larp checkout, instead of the config's @[shader] repo@.
    , shaders :: Maybe FilePath
    -- ^ The title's shader file, instead of the config's @[shader] file@.
    }
    deriving stock (Eq, Show)


-- | @mutate@'s options.
data MutateOptions = MutateOptions
    { planFile :: FilePath
    , cores :: Maybe CoreChoice
    -- ^ Instead of the config's @[cpu] default@.
    , jobs :: Maybe Natural
    -- ^ Mutants at once, instead of a quarter of the CPUs taken.
    , timeout :: Maybe Natural
    -- ^ Seconds per mutant, instead of ten times the baseline's and a
    -- minute.
    , keep :: Bool
    -- ^ Leave the copies and logs in place.
    , json :: Bool
    }
    deriving stock (Eq, Show)


-- | The outcome of parsing: run, or print help or the version and stop.
data Parsed
    = Run Invocation
    | ShowText String
    deriving stock (Eq, Show)
