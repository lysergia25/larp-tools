{-# LANGUAGE TypeFamilies #-}

{- | Writing a comment in an issue's or a pull request's conversation. A
function without this effect cannot comment. Never retried
("LarpTools.Forge.Http").
-}
module LarpTools.Forge.Effect.CommentWrites
    ( CommentWrites (..)
    , createComment
    , runCommentWritesHttp
    , runCommentWritesRefused
    ) where

import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, postOne)
import LarpTools.Forge.Issue (IssueComment)
import LarpTools.Forge.Types (ApiPath, ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeIssueComment, encodeNewComment)
import LarpTools.Log (Log)


-- | The comment write.
data CommentWrites :: Effect where
    CreateComment :: RepoRef -> ForgeNumber -> Text -> CommentWrites m (Either ApiFailure IssueComment)


type instance DispatchOf CommentWrites = Dynamic


-- | Add a comment to a thread. The forge refuses (403) on a locked thread
-- unless we may write to the repository.
createComment :: (CommentWrites :> es) => RepoRef -> ForgeNumber -> Text -> Eff es (Either ApiFailure IssueComment)
createComment repo number body = send $ CreateComment repo number body


-- | Write to the forge. Forgejo and GitHub take and answer a comment
-- alike (@POST .../issues/{number}/comments@).
runCommentWritesHttp :: (IOE :> es, Log :> es) => Client -> Eff (CommentWrites : es) a -> Eff es a
runCommentWritesHttp client = interpret_ $ \case
    CreateComment repo number body -> postOne client (commentsPath repo number) (encodeNewComment body) decodeIssueComment


-- | Send nothing: the write fails as forbidden. A dry run runs with this.
runCommentWritesRefused :: Eff (CommentWrites : es) a -> Eff es a
runCommentWritesRefused = interpret_ $ \case
    CreateComment repo number _ -> pure $ Left $ Forbidden (commentsPath repo number) "dry run: no write is sent"


commentsPath :: RepoRef -> ForgeNumber -> ApiPath
commentsPath repo number = apiPath $ repoSegments repo <> ["issues", T.pack $ show number.unForgeNumber, "comments"]
