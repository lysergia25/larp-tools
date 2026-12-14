{- | Decoders from GitHub's REST JSON into the same closed types the
Forgejo decoders make ("LarpTools.Forge.Wire"), and the encoders of what
the tool sends GitHub. Where GitHub's shapes differ: a pull request's
@locked@ and @merged_at@ (a listing has no @merged@ or @mergeable@), a
review's @DISMISSED@ state, a diff-line comment's @line@ and @side@, a
tag as a git ref, a branch's @commit.sha@. The forge's shared shapes (a
login, an issue comment, an asset) come from "LarpTools.Forge.Wire".
Fields the tool does not use are ignored.
-}
module LarpTools.Forge.Wire.GitHub
    ( -- * Decoders
      decodePull
    , decodeNodeId
    , decodeReview
    , decodeReviewCommentCount
    , decodeReviewCommentOf
    , decodeReviewComment
    , decodeThread
    , decodeSearchNumber
    , decodeTimelineEntry
    , joinMergeCloses
    , decodeRelease
    , TagTarget (..)
    , decodeTagRef
    , decodeTagObject
    , decodeBranchCommit
    , decodeVersions
    , decodeReadyAnswer
    , decodeReadiness

      -- * Encoders
    , eventWire
    , encodeNewReview
    , encodeSubmission
    , encodeDismissal
    , encodeNewPull
    , encodeNewRelease
    , readyMutation
    , readinessQuery
    ) where

import Control.Applicative ((<|>))
import Data.Aeson (Object, Value (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Functor ((<&>))
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Numeric.Natural (Natural)

import Data.Aeson.Key qualified as Key
import Data.Aeson.Types qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Forge.Issue (Thread (..), ThreadKind (..), ThreadState (..))
import LarpTools.Forge.Pull
    ( BranchHead (..)
    , Head (..)
    , MergeState (..)
    , NewPull (..)
    , PrState (..)
    , PullRequest (..)
    , Readiness (..)
    , parseMergeStatus
    , parseReviewDecision
    )
import LarpTools.Forge.Release
    ( Channel (..)
    , NewRelease (..)
    , Publication (..)
    , Release (..)
    , ReleaseId (..)
    )
import LarpTools.Forge.Review
    ( InlineComment (..)
    , NewReview (..)
    , PostedLine (..)
    , Review (..)
    , ReviewComment (..)
    , ReviewCommentId (..)
    , ReviewEvent (..)
    , ReviewId (..)
    , ReviewState (..)
    , Reviewer (..)
    )
import LarpTools.Forge.Timeline (Push (..), TimelineEntry (..), TimelineEvent (..), TimelineId (..))
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , LabelName (..)
    , Login (..)
    , ServerVersion (..)
    , Sha
    , Tag (..)
    , renderSha
    )
import LarpTools.Forge.Wire (decodeAsset)
import LarpTools.Forge.Wire.Internal (decodeLogin, decodeRepoRef, decodeSha, decodeTime, natural, nullableList)
import LarpTools.Review.Diff (Side (..), positionExtraLines, positionLine, positionPath, positionSide)


-- | A pull request (@GET /repos/{owner}/{repo}/pulls/{number}@, and the
-- listing's simpler shape). Merged is @merged_at@ set, which both shapes
-- carry; @mergeable@ is 'MergeNotComputed' when GitHub sends @null@ (it is
-- still computing) or leaves it out (a listing).
decodePull :: Value -> Parser PullRequest
decodePull = withObject "PullRequest" $ \o -> do
    number <- ForgeNumber <$> o .: "number"
    title <- o .: "title"
    body <- fromMaybe "" <$> o .:? "body"
    author <- o .: "user" >>= decodeLogin
    mergedAt <- o .:? "merged_at" :: Parser (Maybe Text)
    state <-
        o .: "state" >>= \case
            ("open" :: Text) | isJust mergedAt -> fail "state: open and merged at once"
            "open" -> pure Open
            "closed" -> pure $ if isJust mergedAt then Merged else Closed
            other -> fail $ "state: unknown value " <> show other
    draft <- fromMaybe False <$> o .:? "draft"
    headInfo <- o .: "head" >>= decodeHead
    headLabel <- o .: "head" >>= withObject "head" (\h -> fromMaybe "" <$> h .:? "label")
    baseRef <- o .: "base" >>= withObject "base" (fmap BranchName . (.: "ref"))
    locked <- o .: "locked"
    mergeable <-
        o .:? "mergeable" <&> \case
            Nothing -> MergeNotComputed
            Just True -> MergesCleanly
            Just False -> HasConflicts
    requestedReviewers <- nullableList o "requested_reviewers" decodeLogin
    labels <- nullableList o "labels" $ withObject "Label" $ fmap LabelName . (.: "name")
    url <- o .: "html_url"
    pure
        PullRequest
            { number
            , title
            , body
            , author
            , state
            , draft
            , head = headInfo
            , headLabel
            , baseRef
            , locked
            , mergeable
            , requestedReviewers
            , labels
            , url
            }


-- | A head: its branch and the repository it is in, or (when that
-- repository was deleted, @repo: null@) the branch and commit alone.
decodeHead :: Value -> Parser Head
decodeHead = withObject "head" $ \o -> do
    ref <- BranchName <$> o .: "ref"
    sha <- o .: "sha" >>= decodeSha
    o .:? "repo" >>= \case
        Nothing -> pure $ HeadRepoGone ref sha
        Just Null -> pure $ HeadRepoGone ref sha
        Just r -> do
            repo <- decodeRepoRef r
            pure $ FromBranch BranchHead {repo, branch = ref, sha}


-- | An object's GraphQL id (@node_id@), which GraphQL mutations take.
decodeNodeId :: Value -> Parser Text
decodeNodeId = withObject "node" (.: "node_id")


-- | One review (@GET .../pulls/{number}/reviews@ and one by id), with its
-- diff-line comment count, which GitHub's review does not carry: the
-- interpreter counts them ('decodeReviewCommentCount'). @DISMISSED@ is a
-- dismissed approval or change request ('DismissedVerdict'); GitHub has
-- no stale mark (a branch rule that dismisses stale approvals makes them
-- @DISMISSED@).
decodeReview :: (ReviewId -> Natural) -> Value -> Parser Review
decodeReview countOf = withObject "PullRequestReview" $ \o -> do
    reviewId <- ReviewId <$> (o .: "id" >>= natural "id")
    reviewer <- ByUser <$> (o .: "user" >>= decodeLogin)
    state <- o .: "state" >>= reviewState
    commit <- o .:? "commit_id" >>= traverse decodeSha
    submittedAt <- o .:? "submitted_at" >>= traverse decodeTime
    body <- fromMaybe "" <$> o .:? "body"
    url <- o .: "html_url"
    pure
        Review
            { reviewId
            , reviewer
            , state
            , commit
            , stale = False
            , dismissed = state == DismissedVerdict
            , submittedAt
            , body
            , codeComments = countOf reviewId
            , url
            }


-- | GitHub's review states.
reviewState :: Text -> Parser ReviewState
reviewState = \case
    "APPROVED" -> pure Approved
    "CHANGES_REQUESTED" -> pure ChangesRequested
    "COMMENTED" -> pure Commented
    "PENDING" -> pure PendingReview
    "DISMISSED" -> pure DismissedVerdict
    other -> fail $ "review state: unknown value " <> show other


-- | Which review a diff-line comment belongs to, for counting a pull
-- request's comments per review (@GET .../pulls/{number}/comments@).
decodeReviewCommentCount :: Value -> Parser (Maybe ReviewId)
decodeReviewCommentCount =
    withObject "PullRequestReviewComment" $ \o ->
        o .:? "pull_request_review_id" >>= traverse (fmap ReviewId . natural "pull_request_review_id")


-- | One comment of a pull request's listing
-- (@GET .../pulls/{number}/comments@) when it belongs to the review, else
-- 'Nothing'. Only the review's own comments are read whole, so another
-- review's comment cannot fail the listing.
decodeReviewCommentOf :: ReviewId -> Value -> Parser (Maybe ReviewComment)
decodeReviewCommentOf review value = do
    owner <- decodeReviewCommentCount value
    if owner == Just review
        then Just <$> decodeReviewComment value
        else pure Nothing


-- | One comment on a diff line, as a pull request's listing has it
-- (@GET .../pulls/{number}/comments@). It sits on @line@ of its @side@
-- (@RIGHT@ the new file, @LEFT@ the old), and a range starts at
-- @start_line@; once the head moved past it, @line@ is @null@ and the
-- @original_@ fields say where it was. A comment on the whole file
-- (@subject_type: file@) has no line, and one whose reply names neither
-- line is 'OnUnknownLine' (the per-review listing,
-- @GET .../reviews/{id}/comments@, is GitHub's legacy shape: never a line
-- or a side).
decodeReviewComment :: Value -> Parser ReviewComment
decodeReviewComment = withObject "PullRequestReviewComment" $ \o -> do
    commentId <- ReviewCommentId <$> (o .: "id" >>= natural "id")
    review <- ReviewId <$> (o .: "pull_request_review_id" >>= natural "pull_request_review_id")
    author <- o .: "user" >>= decodeLogin
    body <- o .: "body"
    path <- o .: "path"
    subject <- fromMaybe "line" <$> o .:? "subject_type"
    (line, extraLines) <- case subject :: Text of
        "file" -> pure (OnFile, 0)
        _ -> placed o
    createdAt <- o .: "created_at" >>= decodeTime
    url <- o .: "html_url"
    pure ReviewComment {commentId, review, author, body, path, line, extraLines, createdAt, url}
  where
    placed o = do
        current <- o .:? "line"
        original <- o .:? "original_line"
        maybe (pure (OnUnknownLine, 0)) (named o current) $ current <|> original
    named o current given = do
        lastLine <- natural "line" given
        start <-
            (if isJust current then o .:? "start_line" else o .:? "original_start_line")
                >>= traverse (natural "start_line")
        side <- o .:? "start_side" >>= maybe (o .: "side") pure . nonNull
        let firstLine = fromMaybe lastLine start
        if firstLine > lastLine
            then fail $ "start_line " <> show firstLine <> " is after line " <> show lastLine
            else do
                posted <- case side :: Text of
                    "RIGHT" -> pure $ OnNewLine firstLine
                    "LEFT" -> pure $ OnOldLine firstLine
                    other -> fail $ "side: unknown value " <> show other
                pure (posted, lastLine - firstLine)
    nonNull = \case
        Just (String s) -> Just s
        _ -> Nothing


-- | An issue or pull request in a listing or alone
-- (@GET /repos/{owner}/{repo}/issues[/{number}]@, a search's items): a
-- pull request carries a @pull_request@ object.
decodeThread :: Value -> Parser Thread
decodeThread = withObject "Issue" $ \o -> do
    number <- ForgeNumber <$> o .: "number"
    author <- o .: "user" >>= decodeLogin
    pull <- o .:? "pull_request"
    let kind = maybe IssueThread (const PullThread) (pull :: Maybe Value)
    state <-
        o .: "state" >>= \case
            "open" -> pure ThreadOpen
            "closed" -> pure ThreadClosed
            other -> fail $ "state: unknown value " <> show (other :: Text)
    locked <- o .: "locked"
    updatedAt <- o .: "updated_at" >>= decodeTime
    pure Thread {number, author, kind, state, locked, updatedAt}


-- | A search item's number (@GET /search/issues@).
decodeSearchNumber :: Value -> Parser ForgeNumber
decodeSearchNumber = withObject "Issue" $ fmap ForgeNumber . (.: "number")


-- | One timeline entry (@GET .../issues/{number}/timeline@), or 'Nothing'
-- for the events no command acts on. GitHub's list of event names is open
-- (replies carry ones its docs do not list, such as
-- @added_to_merge_queue@ and @auto_merge_enabled@), so the others are
-- left out rather than refused. @committed@ entries are left out too:
-- they name a commit, not who pushed it or when, and have no id; a push
-- shows as a moved head ('head_ref_force_pushed' for a force push).
decodeTimelineEntry :: Value -> Parser (Maybe TimelineEntry)
decodeTimelineEntry = withObject "TimelineEvent" $ \o -> do
    kind <- o .: "event"
    case kind :: Text of
        "commented" -> do
            body <- fromMaybe "" <$> o .:? "body"
            Just <$> entry o "created_at" "user" (CommentAdded body)
        "reviewed" -> do
            rid <- ReviewId <$> (o .: "id" >>= natural "id")
            Just <$> entry o "submitted_at" "user" (ReviewSubmitted rid)
        "head_ref_force_pushed" -> do
            commit <- o .:? "commit_id" >>= traverse decodeSha
            Just <$> entry o "created_at" "actor" (HeadPushed Push {forced = True, commits = maybe [] pure commit})
        "closed" -> Just <$> entry o "created_at" "actor" StateClosed
        "reopened" -> Just <$> entry o "created_at" "actor" StateReopened
        "merged" -> Just <$> entry o "created_at" "actor" StateMerged
        _ -> pure Nothing
  where
    entry :: Object -> Aeson.Key -> Aeson.Key -> TimelineEvent -> Parser TimelineEntry
    entry o timeKey actorKey event = do
        entryId <- TimelineId <$> (o .: "id" >>= natural "id")
        actor <- o .:? actorKey >>= traverse decodeLogin . nonNullValue
        at <- o .: timeKey >>= decodeTime
        url <- fromMaybe "" <$> o .:? "html_url"
        pure TimelineEntry {entryId, actor, at, url, event}
    nonNullValue = \case
        Just Null -> Nothing
        other -> other


-- | GitHub writes a merge as @merged@ and then @closed@, at the same time
-- by the same person; Forgejo's timeline has the merge alone, which is
-- what the commands expect. Drop such a close.
joinMergeCloses :: [TimelineEntry] -> [TimelineEntry]
joinMergeCloses entries = filter (not . mergeClose) entries
  where
    merges = [(e.at, e.actor) | e <- entries, e.event == StateMerged]
    mergeClose e = e.event == StateClosed && (e.at, e.actor) `elem` merges


-- | A release (by tag, the listing, @releases/latest@, the answers to
-- writes). GitHub may send @null@ for the name and the body.
decodeRelease :: Value -> Parser Release
decodeRelease = withObject "Release" $ \o -> do
    releaseId <- ReleaseId <$> (o .: "id" >>= natural "id")
    tag <- Tag <$> o .: "tag_name"
    target <- o .: "target_commitish"
    title <- fromMaybe "" <$> o .:? "name"
    body <- fromMaybe "" <$> o .:? "body"
    author <- o .: "author" >>= decodeLogin
    draft <- o .: "draft"
    pre <- o .: "prerelease"
    assets <- nullableList o "assets" decodeAsset
    pure
        Release
            { releaseId
            , tag
            , target
            , title
            , body
            , author
            , publication = if draft then Draft else Published
            , channel = if pre then PreRelease else Stable
            , assets
            }


-- | What a tag ref names: a commit (a lightweight tag) or an annotated
-- tag object, whose own target is read next.
data TagTarget
    = TagCommit Sha
    | TagObject Sha
    deriving stock (Eq, Show)


-- | @GET /repos/{owner}/{repo}/git/ref/tags/{tag}@: its @object@.
decodeTagRef :: Value -> Parser TagTarget
decodeTagRef = withObject "GitRef" $ \o -> o .: "object" >>= tagTarget


-- | @GET /repos/{owner}/{repo}/git/tags/{sha}@: an annotated tag's
-- @object@ (a commit, or another tag).
decodeTagObject :: Value -> Parser TagTarget
decodeTagObject = withObject "GitTag" $ \o -> o .: "object" >>= tagTarget


-- | A git object a tag names, by its type.
tagTarget :: Value -> Parser TagTarget
tagTarget = withObject "object" $ \t -> do
    sha <- t .: "sha" >>= decodeSha
    t .: "type" >>= \case
        ("commit" :: Text) -> pure $ TagCommit sha
        "tag" -> pure $ TagObject sha
        other -> fail $ "object type: a tag names a " <> T.unpack other <> ", not a commit"


-- | A branch's tip (@GET /repos/{owner}/{repo}/branches/{branch}@):
-- @commit.sha@.
decodeBranchCommit :: Value -> Parser Sha
decodeBranchCommit = withObject "Branch" $ \o ->
    o .: "commit" >>= withObject "Commit" (\c -> c .: "sha" >>= decodeSha)


-- | @GET /versions@: the REST API versions GitHub serves, as the server's
-- version.
decodeVersions :: Value -> Parser ServerVersion
decodeVersions v = do
    versions <- Aeson.parseJSON v :: Parser [Text]
    pure $ ServerVersion $ "GitHub REST API " <> T.intercalate ", " versions


-- | The answer to 'readyMutation': the pull request's draft flag after.
decodeReadyAnswer :: Value -> Parser Bool
decodeReadyAnswer =
    withObject "data" $ \o ->
        o .: "markPullRequestReadyForReview"
            >>= withObject "payload" (.: "pullRequest")
            >>= withObject "PullRequest" (.: "isDraft")


-- | The answer to 'readinessQuery' for the same numbers: each pull
-- request's @reviewDecision@ (@null@ is none) and @mergeStateStatus@
-- (@UNKNOWN@ is no reading yet), by number. A value GitHub has not
-- documented fails the decoding.
decodeReadiness :: [ForgeNumber] -> Value -> Parser (Map.Map ForgeNumber Readiness)
decodeReadiness numbers =
    withObject "data" $ \o ->
        o .: "repository" >>= withObject "Repository" (\r -> Map.fromList <$> traverse (\n -> (n,) <$> (r .: readinessAlias n >>= one)) numbers)
  where
    one = withObject "PullRequest" $ \o -> do
        decision <- o .:? "reviewDecision" >>= traverse (known "reviewDecision" parseReviewDecision)
        status <-
            o .: "mergeStateStatus" >>= \case
                "UNKNOWN" -> pure Nothing
                other -> Just <$> known "mergeStateStatus" parseMergeStatus other
        pure Readiness {decision, status}
    known :: String -> (Text -> Maybe a) -> Text -> Parser a
    known field parse raw = maybe (fail $ field <> ": unknown value " <> show raw) pure $ parse raw


-- | An event's spelling when submitting a review
-- (@POST .../reviews/{id}/events@): @APPROVE@, @REQUEST_CHANGES@,
-- @COMMENT@.
eventWire :: ReviewEvent -> Text
eventWire = \case
    Approve -> "APPROVE"
    RequestChanges -> "REQUEST_CHANGES"
    Comment -> "COMMENT"


-- | @POST .../pulls/{number}/reviews@ without an event, which GitHub
-- keeps pending: the commit and each comment on its file line (@line@,
-- @side@), a range from @start_line@ on the same side.
encodeNewReview :: NewReview -> Value
encodeNewReview review =
    object
        [ "commit_id" .= renderSha review.commit
        , "body" .= review.body
        , "comments" .= map comment review.comments
        ]
  where
    comment c =
        let first = positionLine c.at
            extra = positionExtraLines c.at
            side = case positionSide c.at of
                NewSide -> "RIGHT" :: Text
                OldSide -> "LEFT"
         in object $
                [ "path" .= positionPath c.at
                , "body" .= c.body
                , "line" .= (first + extra)
                , "side" .= side
                ]
                    <> (if extra > 0 then ["start_line" .= first, "start_side" .= side] else [])


-- | @POST .../reviews/{id}/events@: the event and the body.
encodeSubmission :: ReviewEvent -> Text -> Value
encodeSubmission event body = object ["event" .= eventWire event, "body" .= body]


-- | @PUT .../reviews/{id}/dismissals@: the message, event @DISMISS@.
encodeDismissal :: Text -> Value
encodeDismissal message = object ["message" .= message, "event" .= ("DISMISS" :: Text)]


-- | @POST /repos/{owner}/{repo}/pulls@: the head as @owner:branch@ (a
-- branch of the owner's fork), and the draft flag.
encodeNewPull :: NewPull -> Value
encodeNewPull new =
    object
        [ "head" .= (new.headOwner.unLogin <> ":" <> new.headBranch.unBranchName)
        , "base" .= new.base.unBranchName
        , "title" .= new.title
        , "body" .= new.body
        , "draft" .= new.draft
        ]


-- | @POST /repos/{owner}/{repo}/releases@: published, the tag made at the
-- target branch's tip, stable or a pre-release. A stable release is
-- made Latest (@make_latest@), which the release's read-back checks; a
-- pre-release cannot be.
encodeNewRelease :: NewRelease -> Value
encodeNewRelease new =
    object
        [ "tag_name" .= new.tag.unTag
        , "target_commitish" .= new.target.unBranchName
        , "name" .= new.title
        , "body" .= new.body
        , "draft" .= False
        , "prerelease" .= (new.channel == PreRelease)
        , "make_latest" .= (if new.channel == PreRelease then "false" else "true" :: Text)
        ]


-- | GraphQL's @markPullRequestReadyForReview@ for the pull request whose
-- @node_id@ is @$id@, answering its draft flag after.
readyMutation :: Text
readyMutation =
    "mutation($id: ID!) { markPullRequestReadyForReview(input: {pullRequestId: $id}) { pullRequest { isDraft } } }"


-- | GraphQL's @reviewDecision@ and @mergeStateStatus@ of the pull
-- requests of @$owner/$name@ with these numbers, one aliased
-- @pullRequest@ each (@p<number>@).
readinessQuery :: [ForgeNumber] -> Text
readinessQuery numbers =
    "query($owner: String!, $name: String!) { repository(owner: $owner, name: $name) { "
        <> T.unwords
            [ Key.toText (readinessAlias n) <> ": pullRequest(number: " <> T.pack (show n.unForgeNumber) <> ") { reviewDecision mergeStateStatus }"
            | n <- numbers
            ]
        <> " } }"


readinessAlias :: ForgeNumber -> Key.Key
readinessAlias n = Key.fromString $ "p" <> show n.unForgeNumber
