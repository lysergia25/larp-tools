{-# LANGUAGE TypeFamilies #-}

-- | Reading a thread's timeline.
module LarpTools.Forge.Effect.Timeline
    ( Timeline (..)
    , getTimeline
    , runTimelineHttp
    , runTimelineForgejo
    , runTimelineGitHub
    ) where

import Data.Maybe (catMaybes)
import Data.Time (UTCTime)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, clientForge, getPages, timeParam)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Timeline (TimelineEntry (..))
import LarpTools.Forge.Types (ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeTimelineEntry)
import LarpTools.Log (Log)

import LarpTools.Forge.Wire.GitHub qualified as GitHub


-- | The timeline operation.
data Timeline :: Effect where
    GetTimeline :: RepoRef -> ForgeNumber -> UTCTime -> Timeline m (Either ApiFailure [TimelineEntry])


type instance DispatchOf Timeline = Dynamic


-- | A thread's timeline entries made at or after the time, oldest first.
-- Entries the forge could not render arrive as @null@ and are skipped.
getTimeline :: (Timeline :> es) => RepoRef -> ForgeNumber -> UTCTime -> Eff es (Either ApiFailure [TimelineEntry])
getTimeline repo number since = send $ GetTimeline repo number since


-- | Answer from the client's forge.
runTimelineHttp :: (IOE :> es, Log :> es) => Client -> Eff (Timeline : es) a -> Eff es a
runTimelineHttp client = case clientForge client of
    Forgejo -> runTimelineForgejo client
    GitHub -> runTimelineGitHub client


-- | Answer from a Forgejo host, which filters by time itself.
runTimelineForgejo :: (IOE :> es, Log :> es) => Client -> Eff (Timeline : es) a -> Eff es a
runTimelineForgejo client = interpret_ $ \case
    GetTimeline repo number since ->
        getPages
            client
            (apiPath $ repoSegments repo <> ["issues", T.pack $ show number.unForgeNumber, "timeline"])
            [("since", timeParam since)]
            decodeTimelineEntry


-- | Answer from GitHub, whose timeline takes no time: the whole timeline,
-- the events no command acts on left out, a merge's own close joined to
-- the merge, then the entries at or after the time.
runTimelineGitHub :: (IOE :> es, Log :> es) => Client -> Eff (Timeline : es) a -> Eff es a
runTimelineGitHub client = interpret_ $ \case
    GetTimeline repo number since ->
        fmap (filter ((>= since) . (.at)) . GitHub.joinMergeCloses . catMaybes)
            <$> getPages
                client
                (apiPath $ repoSegments repo <> ["issues", T.pack $ show number.unForgeNumber, "timeline"])
                []
                GitHub.decodeTimelineEntry
