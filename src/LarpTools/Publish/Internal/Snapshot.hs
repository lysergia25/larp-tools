{- | The snapshot's branch and tag on the fork, as the steps that need them
unmade or unmoved check them.
-}
module LarpTools.Publish.Internal.Snapshot
    ( snapshotAbsent
    , snapshotUnmoved
    ) where

import Control.Monad (unless)
import Control.Monad.Trans.Except (throwE)
import Data.Maybe (isJust)

import Data.Text qualified as T

import LarpTools.Forge.Effect.Refs (getBranchCommit, getTagCommit)
import LarpTools.Forge.Types (BranchName (..), Sha, Tag (..), renderRepoRef, renderSha)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.Internal (Run, Steps, absent)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.PlayList (Names (..))
import LarpTools.Publish.State (UpdateOf (..))
import LarpTools.Publish.Types (PublishSettings (..))


-- | Neither the snapshot branch nor its tag is on the fork.
snapshotAbsent :: (Steps es) => PublishSettings -> Names -> Run es ()
snapshotAbsent s names = do
    branch <- absent $ getBranchCommit s.site.fork names.snapshot
    tag <- absent $ getTagCommit s.site.fork names.tag
    let found = ["the branch " <> names.snapshot.unBranchName | isJust branch] <> ["the tag " <> names.tag.unTag | isJust tag]
    unless (null found) $ throwE $ Refused $ "already on " <> renderRepoRef s.site.fork <> ": " <> T.intercalate ", " found


-- | --update: the branch and the tag on the fork are where check saw them
-- (for the release step, the branch may be at the new inputs commit).
snapshotUnmoved :: (Steps es) => PublishSettings -> Names -> UpdateOf -> Sha -> Bool -> Run es ()
snapshotUnmoved s names u commit releasing = do
    tip <- absent $ getBranchCommit s.site.fork names.snapshot
    unless (tip == Just u.oldTip || (releasing && tip == Just commit)) $
        throwE $
            Refused $
                "--update: " <> renderRepoRef s.site.fork <> " has " <> names.snapshot.unBranchName <> " at '" <> maybe "nothing" renderSha tip <> "', not " <> renderSha u.oldTip <> " as at the check step"
    tag <- absent $ getTagCommit s.site.fork names.tag
    unless (tag == Just u.tagCommit) $
        throwE $
            Refused $
                "--update: " <> renderRepoRef s.site.fork <> " has the tag " <> names.tag.unTag <> " at '" <> maybe "nothing" renderSha tag <> "', not " <> renderSha u.tagCommit <> " as at the check step"
