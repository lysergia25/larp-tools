{-# LANGUAGE TypeFamilies #-}

{- | Reading issues and pull requests as threads: which changed lately, and
a thread's comments.
-}
module LarpTools.Forge.Effect.Issues
    ( Issues (..)
    , listUpdatedSince
    , listIssueComments
    , runIssuesHttp
    ) where

import Data.Time (UTCTime)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, getPages, timeParam)
import LarpTools.Forge.Issue (IssueComment, Thread)
import LarpTools.Forge.Types (ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeIssueComment, decodeThread)
import LarpTools.Log (Log)


-- | The thread operations.
data Issues :: Effect where
    ListUpdatedSince :: RepoRef -> UTCTime -> Issues m (Either ApiFailure [Thread])
    ListIssueComments :: RepoRef -> ForgeNumber -> Issues m (Either ApiFailure [IssueComment])


type instance DispatchOf Issues = Dynamic


-- | Every issue and pull request, open or closed, updated at or after the
-- time. A comment, review, push or state change updates a thread.
listUpdatedSince :: (Issues :> es) => RepoRef -> UTCTime -> Eff es (Either ApiFailure [Thread])
listUpdatedSince repo since = send $ ListUpdatedSince repo since


-- | Every comment in a thread's conversation, oldest first.
listIssueComments :: (Issues :> es) => RepoRef -> ForgeNumber -> Eff es (Either ApiFailure [IssueComment])
listIssueComments repo number = send $ ListIssueComments repo number


-- | Answer from the forge.
runIssuesHttp :: (IOE :> es, Log :> es) => Client -> Eff (Issues : es) a -> Eff es a
runIssuesHttp client = interpret_ $ \case
    ListUpdatedSince repo since ->
        getPages
            client
            (apiPath $ repoSegments repo <> ["issues"])
            [("state", "all"), ("since", timeParam since)]
            decodeThread
    ListIssueComments repo number ->
        getPages
            client
            (apiPath $ repoSegments repo <> ["issues", T.pack $ show number.unForgeNumber, "comments"])
            []
            decodeIssueComment
