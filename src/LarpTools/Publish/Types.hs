{- | What a @publish@ run is given: the command line's choices, the
host's and this machine's settings, and the step.
-}
module LarpTools.Publish.Types
    ( PublishFlags (..)
    , PublishSettings (..)
    , PublishInput (..)
    ) where

import Data.Text (Text)
import Data.Time (UTCTime)

import LarpTools.Config.Token (GitAuth)
import LarpTools.Forge.Types (BaseUrl, BranchName, HostId, Login, UserAgent)
import LarpTools.Publish.Markup (Site)
import LarpTools.Publish.PlayList (Stamp)
import LarpTools.Publish.Step (Step)
import LarpTools.Publish.Tester (TesterName)
import LarpTools.Release.Spec (ReleaseSpec)
import LarpTools.Review.Privacy (Term)


-- | The command line's choices.
data PublishFlags = PublishFlags
    { unplayed :: Bool
    , update :: Bool
    , lead :: Maybe FilePath
    -- ^ inputs: markdown printed first in the notes (what this release
    -- is for), recorded as @lead.md@.
    , time :: Maybe Stamp
    -- ^ check: the snapshot's time instead of now.
    , dryRun :: Bool
    , tester :: Maybe TesterName
    -- ^ A test build of the installed build, uploaded as a package
    -- version instead of released ("LarpTools.Publish.Tester").
    }
    deriving stock (Eq, Show)


-- | The host, this machine's paths, and the release knowledge.
data PublishSettings = PublishSettings
    { site :: Site
    , baseUrl :: BaseUrl
    , hostId :: HostId
    , agent :: UserAgent
    , gitUser :: Login
    -- ^ Pushes to the fork and makes the release.
    , forkRemote :: Text
    , pushAuth :: Maybe GitAuth
    -- ^ For a push to the forge; absent without a token.
    , repo :: FilePath
    , out :: FilePath
    -- ^ Absolute.
    , listFile :: FilePath
    , templateFile :: FilePath
    , switchesFile :: FilePath
    , playDir :: Maybe FilePath
    , playBranch :: BranchName
    , owner :: Text
    , terms :: [Term]
    , baseZip :: Maybe FilePath
    -- ^ The base release's UPDATE zip for package, instead of the one
    -- check fetched.
    , toolVersion :: Text
    , spec :: ReleaseSpec
    }


-- | A run.
data PublishInput = PublishInput
    { step :: Step
    , flags :: PublishFlags
    , settings :: PublishSettings
    , now :: UTCTime
    }
