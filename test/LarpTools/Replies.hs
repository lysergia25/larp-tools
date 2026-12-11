{- | The forge's JSON for the tool's own values, shaped as Forgejo sends
them (the keys the decoders read, with the forge's spellings), so a local
server can answer from a test's state. Each one decodes back to the value
it was made from ('LarpTools.Forge.WireTest' checks that).
-}
module LarpTools.Replies
    ( pullReply
    , reviewReply
    , commentReply
    , threadReply
    , ok
    , created
    , listing
    , missing
    , forbidden
    ) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import Network.HTTP.Types (status200, status201, status403, status404)
import Network.Wai (Response)

import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T

import LarpTools.Fixture (jsonReply)
import LarpTools.Forge.Issue (CommentId (..), IssueComment (..), Thread (..), ThreadKind (..), ThreadState (..))
import LarpTools.Forge.Pull (BranchHead (..), Head (..), MergeState (..), PrState (..), PullRequest (..))
import LarpTools.Forge.Review (Review (..), ReviewId (..), ReviewState (..), Reviewer (..))
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , LabelName (..)
    , Login (..)
    , Owner (..)
    , RepoName (..)
    , RepoRef (..)
    , TeamName (..)
    , renderSha
    , renderTimestamp
    )


-- | @GET /repos/{owner}/{repo}/pulls/{index}@'s answer.
pullReply :: PullRequest -> Value
pullReply p =
    object
        [ "number" .= p.number.unForgeNumber
        , "title" .= p.title
        , "body" .= p.body
        , "user" .= user p.author
        , "state" .= (if p.state == Open then "open" else "closed" :: Text)
        , "merged" .= (p.state == Merged)
        , "draft" .= p.draft
        , "is_locked" .= p.locked
        , "mergeable" .= (p.mergeable == MergesCleanly)
        , "requested_reviewers" .= map user p.requestedReviewers
        , "labels" .= [object ["name" .= l.unLabelName] | l <- p.labels]
        , "html_url" .= p.url
        , "base" .= object ["ref" .= p.baseRef.unBranchName]
        , "head" .= case p.head of
            FromBranch b -> object ["ref" .= b.branch.unBranchName, "sha" .= renderSha b.sha, "repo" .= repo b.repo, "label" .= p.headLabel]
            FrozenImport sha -> object ["ref" .= ("refs/pull/" <> T.pack (show p.number.unForgeNumber) <> "/head"), "sha" .= renderSha sha, "label" .= p.headLabel]
            HeadRepoGone branch sha -> object ["ref" .= branch.unBranchName, "sha" .= renderSha sha, "repo" .= Aeson.Null, "label" .= p.headLabel]
        ]
  where
    repo r = object ["owner" .= object ["login" .= r.owner.unOwner], "name" .= r.name.unRepoName]


-- | A review, as the listing and @GET .../reviews/{id}@ answer.
reviewReply :: Review -> Value
reviewReply r =
    object
        [ "id" .= r.reviewId.unReviewId
        , "user" .= case r.reviewer of
            ByUser who -> user who
            ByTeam _ -> Aeson.Null
        , "team" .= case r.reviewer of
            ByTeam t -> object ["name" .= t.unTeamName]
            ByUser _ -> Aeson.Null
        , "state" .= case r.state of
            Approved -> "APPROVED" :: Text
            ChangesRequested -> "REQUEST_CHANGES"
            Commented -> "COMMENT"
            PendingReview -> "PENDING"
            ReviewRequested -> "REQUEST_REVIEW"
            DismissedVerdict -> "none: Forgejo has no such state"
        , "commit_id" .= maybe "" renderSha r.commit
        , "stale" .= r.stale
        , "dismissed" .= r.dismissed
        , "submitted_at" .= maybe "" renderTimestamp r.submittedAt
        , "body" .= r.body
        , "comments_count" .= r.codeComments
        , "html_url" .= r.url
        ]


-- | A conversation comment.
commentReply :: IssueComment -> Value
commentReply c =
    object
        [ "id" .= c.commentId.unCommentId
        , "user" .= user c.author
        , "body" .= c.body
        , "created_at" .= renderTimestamp c.createdAt
        , "html_url" .= c.url
        ]


-- | @GET /repos/{owner}/{repo}/issues/{index}@'s answer.
threadReply :: Thread -> Value
threadReply t =
    object $
        [ "number" .= t.number.unForgeNumber
        , "user" .= user t.author
        , "state" .= (if t.state == ThreadOpen then "open" else "closed" :: Text)
        , "is_locked" .= t.locked
        , "updated_at" .= renderTimestamp t.updatedAt
        ]
            <> ["pull_request" .= object ["merged" .= False] | t.kind == PullThread]


user :: Login -> Value
user who = object ["login" .= who.unLogin]


-- | 200 with a JSON body.
ok :: Value -> Response
ok = jsonReply status200 [] . Aeson.encode


-- | 201 with a JSON body, as the forge answers a create.
created :: Value -> Response
created = jsonReply status201 [] . Aeson.encode


-- | A one-page listing.
listing :: [Value] -> Response
listing items = jsonReply status200 [("x-total-count", BC.pack $ show $ length items)] $ Aeson.encode items


-- | 404 as the forge sends it.
missing :: Response
missing = jsonReply status404 [] "{\"message\":\"not found\"}"


-- | 403 with the forge's message.
forbidden :: Text -> Response
forbidden msg = jsonReply status403 [] $ Aeson.encode $ object ["message" .= msg]
