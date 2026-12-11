{-# LANGUAGE TypeFamilies #-}

{- | Reading issues and pull requests as threads: one thread, which changed
lately, a thread's comments, and one comment.
-}
module LarpTools.Forge.Effect.Issues
    ( Issues (..)
    , getThread
    , listUpdatedSince
    , listIssueComments
    , getIssueComment
    , runIssuesHttp
    , runIssuesForgejo
    , runIssuesGitHub
    ) where

import Data.Aeson (Value)
import Data.Aeson.Types (Parser)
import Data.Time (UTCTime)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, clientForge, getOne, getPages, timeParam)
import LarpTools.Forge.Issue (CommentId (..), IssueComment, Thread)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Types (ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeIssueComment, decodeThread)
import LarpTools.Log (Log)

import LarpTools.Forge.Wire.GitHub qualified as GitHub


-- | The thread operations.
data Issues :: Effect where
    GetThread :: RepoRef -> ForgeNumber -> Issues m (Either ApiFailure Thread)
    ListUpdatedSince :: RepoRef -> UTCTime -> Issues m (Either ApiFailure [Thread])
    ListIssueComments :: RepoRef -> ForgeNumber -> Issues m (Either ApiFailure [IssueComment])
    GetIssueComment :: RepoRef -> CommentId -> Issues m (Either ApiFailure IssueComment)


type instance DispatchOf Issues = Dynamic


-- | One issue or pull request, as a thread.
getThread :: (Issues :> es) => RepoRef -> ForgeNumber -> Eff es (Either ApiFailure Thread)
getThread repo number = send $ GetThread repo number


-- | Every issue and pull request, open or closed, updated at or after the
-- time. A comment, review, push or state change updates a thread.
listUpdatedSince :: (Issues :> es) => RepoRef -> UTCTime -> Eff es (Either ApiFailure [Thread])
listUpdatedSince repo since = send $ ListUpdatedSince repo since


-- | Every comment in a thread's conversation, oldest first.
listIssueComments :: (Issues :> es) => RepoRef -> ForgeNumber -> Eff es (Either ApiFailure [IssueComment])
listIssueComments repo number = send $ ListIssueComments repo number


-- | One comment by id, in any thread of the repository.
getIssueComment :: (Issues :> es) => RepoRef -> CommentId -> Eff es (Either ApiFailure IssueComment)
getIssueComment repo comment = send $ GetIssueComment repo comment


-- | Answer from the client's forge.
runIssuesHttp :: (IOE :> es, Log :> es) => Client -> Eff (Issues : es) a -> Eff es a
runIssuesHttp client = case clientForge client of
    Forgejo -> runIssuesForgejo client
    GitHub -> runIssuesGitHub client


-- | Answer from a Forgejo host.
runIssuesForgejo :: (IOE :> es, Log :> es) => Client -> Eff (Issues : es) a -> Eff es a
runIssuesForgejo client = interpretIssues client decodeThread


-- | Answer from GitHub: the same paths and comment shape; a thread says
-- @locked@ where Forgejo says @is_locked@.
runIssuesGitHub :: (IOE :> es, Log :> es) => Client -> Eff (Issues : es) a -> Eff es a
runIssuesGitHub client = interpretIssues client GitHub.decodeThread


-- | The requests both forges answer alike, with the forge's thread
-- decoder.
interpretIssues :: (IOE :> es, Log :> es) => Client -> (Value -> Parser Thread) -> Eff (Issues : es) a -> Eff es a
interpretIssues client thread = interpret_ $ \case
    GetThread repo number ->
        getOne client (apiPath $ repoSegments repo <> ["issues", T.pack $ show number.unForgeNumber]) [] thread
    ListUpdatedSince repo since ->
        getPages
            client
            (apiPath $ repoSegments repo <> ["issues"])
            [("state", "all"), ("since", timeParam since)]
            thread
    ListIssueComments repo number ->
        getPages
            client
            (apiPath $ repoSegments repo <> ["issues", T.pack $ show number.unForgeNumber, "comments"])
            []
            decodeIssueComment
    GetIssueComment repo comment ->
        getOne
            client
            (apiPath $ repoSegments repo <> ["issues", "comments", T.pack $ show comment.unCommentId])
            []
            decodeIssueComment
