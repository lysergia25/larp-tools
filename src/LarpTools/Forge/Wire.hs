{- | Decoders from the forge's JSON into the closed types of
"LarpTools.Forge.Pull", "LarpTools.Forge.Review", "LarpTools.Forge.Issue",
"LarpTools.Forge.Timeline", "LarpTools.Forge.Release" and
"LarpTools.Forge.Package". The forge's schema marks no field required, so
each decoder states what it needs; a missing field, an unknown enum value
or an impossible combination fails with the field and value named. Fields
the tool does not use are ignored, so new server fields do not break it.

These are functions rather than 'Data.Aeson.FromJSON' instances: the
domain types stay free of one wire format.
-}
module LarpTools.Forge.Wire
    ( decodePull
    , decodeReview
    , decodeReviewComment
    , decodeThread
    , decodeIssueComment
    , decodeTimelineEntry
    , decodeRelease
    , decodeAsset
    , decodeTagCommit
    , decodeBranchCommit
    , decodeLogin
    , decodeServerVersion
    , decodePackage
    , decodeQuota

      -- * Encoders
    , eventWire
    , encodeNewReview
    , encodeSubmission
    , encodeNewRelease
    , encodeReleaseEdit
    , encodeNewPull
    , encodeTitleEdit
    , encodeNewComment
    , encodeReviewRequest
    , encodeDismissal
    ) where

import Control.Monad (when)
import Data.Aeson (Object, Value (..), object, withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (Parser)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

import Data.Aeson qualified as Aeson (eitherDecodeStrict)
import Data.Aeson.Types qualified as Aeson
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Forge.Issue
    ( CommentId (..)
    , IssueComment (..)
    , Thread (..)
    , ThreadKind (..)
    , ThreadState (..)
    )
import LarpTools.Forge.Package (PackageEntry (..), PackageName (..), PackageVersion (..), Quota (..), QuotaLimit (..))
import LarpTools.Forge.Pull
    ( BranchHead (..)
    , Head (..)
    , NewPull (..)
    , PrState (..)
    , PullRequest (..)
    )
import LarpTools.Forge.Release
    ( Asset (..)
    , AssetId (..)
    , AssetName (..)
    , Channel (..)
    , NewRelease (..)
    , Publication (..)
    , Release (..)
    , ReleaseEdit (..)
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
import LarpTools.Forge.Timeline
    ( OtherKind
    , Push (..)
    , TimelineEntry (..)
    , TimelineEvent (..)
    , TimelineId (..)
    , otherKindName
    )
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , LabelName (..)
    , Login (..)
    , Owner (..)
    , RepoName (..)
    , RepoRef (..)
    , ServerVersion (..)
    , Sha
    , Tag (..)
    , TeamName (..)
    , mkSha
    , renderSha
    )
import LarpTools.Review.Diff
    ( Side (..)
    , positionExtraLines
    , positionLine
    , positionPath
    , positionSide
    )


-- | A pull request (@GET /repos/{owner}/{repo}/pulls/{index}@ and the
-- listing).
decodePull :: Value -> Parser PullRequest
decodePull = withObject "PullRequest" $ \o -> do
    number <- ForgeNumber <$> o .: "number"
    title <- o .: "title"
    body <- o .: "body"
    author <- o .: "user" >>= decodeLogin
    state <- prState =<< ((,) <$> o .: "state" <*> o .: "merged")
    draft <- o .: "draft"
    headInfo <- o .: "head" >>= decodeHead
    headLabel <- o .: "head" >>= withObject "head" (\h -> fromMaybe "" <$> h .:? "label")
    baseRef <- o .: "base" >>= withObject "base" (fmap BranchName . (.: "ref"))
    locked <- o .: "is_locked"
    mergeable <- o .: "mergeable"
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


-- | The forge sends @state@ and @merged@ apart; together they are one of
-- three states, and "open and merged" is refused.
prState :: (Text, Bool) -> Parser PrState
prState = \case
    ("open", False) -> pure Open
    ("closed", False) -> pure Closed
    ("closed", True) -> pure Merged
    ("open", True) -> fail "state: open and merged at once"
    (other, _) -> fail $ "state: unknown value " <> show other


-- | A pull request's head. An imported pull request's head ref is
-- @refs/pull/N/head@ in the base repository.
decodeHead :: Value -> Parser Head
decodeHead = withObject "head" $ \o -> do
    ref <- o .: "ref"
    sha <- o .: "sha" >>= decodeSha
    repo <- o .:? "repo"
    if "refs/pull/" `T.isPrefixOf` ref
        then pure $ FrozenImport sha
        else case repo of
            Nothing -> pure $ HeadRepoGone (BranchName ref) sha
            Just r -> do
                repoRef <- decodeRepoRef r
                pure $ FromBranch BranchHead {repo = repoRef, branch = BranchName ref, sha}


-- | A repository object's owner and name.
decodeRepoRef :: Value -> Parser RepoRef
decodeRepoRef = withObject "Repository" $ \o -> do
    owner <- o .: "owner" >>= decodeLogin
    name <- o .: "name"
    pure RepoRef {owner = Owner owner.unLogin, name = RepoName name}


-- | One review (@GET /repos/{owner}/{repo}/pulls/{index}/reviews@).
decodeReview :: Value -> Parser Review
decodeReview = withObject "PullReview" $ \o -> do
    reviewId <- ReviewId <$> o .: "id"
    reviewer <- decodeReviewer o
    state <- o .: "state" >>= reviewState
    commit <- o .:? "commit_id" >>= traverse decodeSha . emptyAsNothing
    stale <- o .: "stale"
    dismissed <- o .: "dismissed"
    submittedAt <- o .:? "submitted_at" >>= traverse decodeTime . emptyAsNothing
    body <- o .: "body"
    codeComments <- o .: "comments_count" >>= natural "comments_count"
    url <- o .: "html_url"
    pure
        Review
            { reviewId
            , reviewer
            , state
            , commit
            , stale
            , dismissed
            , submittedAt
            , body
            , codeComments
            , url
            }
  where
    -- The forge writes absent strings as "" (Go's zero value).
    emptyAsNothing = \case
        Just "" -> Nothing
        other -> other


-- | One comment on a diff line
-- (@GET /repos/{owner}/{repo}/pulls/{index}/reviews/{id}/comments@). The
-- forge puts a new-file line in @position@ and a removed line in
-- @original_position@, leaving the other 0.
decodeReviewComment :: Value -> Parser ReviewComment
decodeReviewComment = withObject "PullReviewComment" $ \o -> do
    commentId <- ReviewCommentId <$> o .: "id"
    review <- ReviewId <$> o .: "pull_request_review_id"
    author <- o .: "user" >>= decodeLogin
    body <- o .: "body"
    path <- o .: "path"
    newLine <- o .: "position" >>= natural "position"
    oldLine <- o .: "original_position" >>= natural "original_position"
    line <- case (newLine, oldLine) of
        (n, 0) | n > 0 -> pure $ OnNewLine n
        (0, n) | n > 0 -> pure $ OnOldLine n
        _ -> fail $ "position and original_position: one must be set, got " <> show (newLine, oldLine)
    extraLines <- o .: "extra_lines_count" >>= natural "extra_lines_count"
    createdAt <- o .: "created_at" >>= decodeTime
    url <- o .: "html_url"
    pure ReviewComment {commentId, review, author, body, path, line, extraLines, createdAt, url}


-- | An issue or pull request in a listing
-- (@GET /repos/{owner}/{repo}/issues@) or alone
-- (@GET /repos/{owner}/{repo}/issues/{index}@): a pull request carries a
-- @pull_request@ object.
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
    locked <- o .: "is_locked"
    updatedAt <- o .: "updated_at" >>= decodeTime
    pure Thread {number, author, kind, state, locked, updatedAt}


-- | A comment in a thread (@GET /repos/{owner}/{repo}/issues/{index}/comments@,
-- @GET /repos/{owner}/{repo}/issues/comments/{id}@, and the answer to a
-- new comment).
decodeIssueComment :: Value -> Parser IssueComment
decodeIssueComment = withObject "Comment" $ \o -> do
    commentId <- CommentId <$> o .: "id"
    author <- o .: "user" >>= decodeLogin
    body <- o .: "body"
    createdAt <- o .: "created_at" >>= decodeTime
    url <- o .: "html_url"
    pure IssueComment {commentId, author, body, createdAt, url}


-- | One timeline entry (@GET /repos/{owner}/{repo}/issues/{index}/timeline@).
-- A push's commits are JSON inside the entry's body.
decodeTimelineEntry :: Value -> Parser TimelineEntry
decodeTimelineEntry = withObject "TimelineComment" $ \o -> do
    entryId <- TimelineId <$> o .: "id"
    actor <- o .:? "user" >>= traverse decodeLogin . nonNull
    at <- o .: "created_at" >>= decodeTime
    url <- fromMaybe "" <$> o .:? "html_url"
    kind <- o .: "type"
    body <- fromMaybe "" <$> o .:? "body"
    event <- case kind of
        "comment" -> pure $ CommentAdded body
        "review" -> ReviewSubmitted . ReviewId <$> o .: "review_id"
        "pull_push" -> HeadPushed <$> decodePush body
        "close" -> pure StateClosed
        "reopen" -> pure StateReopened
        "merge_pull" -> pure StateMerged
        other -> maybe (fail $ "timeline type: unknown value " <> show other) (pure . OtherEvent) $ lookup other otherKinds
    pure TimelineEntry {entryId, actor, at, url, event}
  where
    nonNull = \case
        Just Null -> Nothing
        other -> other
    otherKinds :: [(Text, OtherKind)]
    otherKinds = [(otherKindName k, k) | k <- [minBound .. maxBound]]


-- | A @pull_push@ entry's body: @{"is_force_push":..,"commit_ids":[..]}@.
decodePush :: Text -> Parser Push
decodePush body = case Aeson.eitherDecodeStrict (TE.encodeUtf8 body) of
    Left why -> fail $ "pull_push body: " <> why
    Right value -> flip (withObject "PushActionContent") value $ \o -> do
        forced <- o .: "is_force_push"
        commits <- o .: "commit_ids" >>= traverse decodeSha
        pure Push {forced, commits}


-- | A review comes from its user, or from a team for a team request.
decodeReviewer :: Object -> Parser Reviewer
decodeReviewer o = do
    user <- o .:? "user"
    team <- o .:? "team"
    case (user, team) of
        (Just u, _) -> ByUser <$> decodeLogin u
        (Nothing, Just t) -> ByTeam . TeamName <$> withObject "Team" (.: "name") t
        (Nothing, Nothing) -> fail "review: neither user nor team"


-- | The forge's review states (Forgejo's @ReviewStateType@).
reviewState :: Text -> Parser ReviewState
reviewState = \case
    "APPROVED" -> pure Approved
    "REQUEST_CHANGES" -> pure ChangesRequested
    "COMMENT" -> pure Commented
    "PENDING" -> pure PendingReview
    "REQUEST_REVIEW" -> pure ReviewRequested
    other -> fail $ "review state: unknown value " <> show other


-- | A release (@GET /repos/{owner}/{repo}/releases/tags/{tag}@, the
-- listing, @releases/latest@, and the answers to writes).
decodeRelease :: Value -> Parser Release
decodeRelease = withObject "Release" $ \o -> do
    releaseId <- ReleaseId <$> (o .: "id" >>= natural "id")
    tag <- Tag <$> o .: "tag_name"
    target <- o .: "target_commitish"
    title <- o .: "name"
    body <- o .: "body"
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


-- | A release's attachment (also the answer to an upload).
decodeAsset :: Value -> Parser Asset
decodeAsset = withObject "Attachment" $ \o -> do
    assetId <- AssetId <$> (o .: "id" >>= natural "id")
    name <- AssetName <$> o .: "name"
    size <- o .: "size" >>= natural "size"
    download <- o .: "browser_download_url"
    pure Asset {assetId, name, size, download}


-- | The commit a tag names (@GET /repos/{owner}/{repo}/tags/{tag}@): its
-- @commit.sha@, already peeled from an annotated tag's object. (The
-- tag's own @id@ is the tag object's, for an annotated tag.)
decodeTagCommit :: Value -> Parser Sha
decodeTagCommit = withObject "Tag" $ \o -> do
    commit <- o .: "commit"
    withObject "CommitMeta" (\c -> c .: "sha" >>= decodeSha) commit


-- | A branch's tip (@GET /repos/{owner}/{repo}/branches/{branch}@): its
-- @commit.id@.
decodeBranchCommit :: Value -> Parser Sha
decodeBranchCommit = withObject "Branch" $ \o -> do
    commit <- o .: "commit"
    withObject "PayloadCommit" (\c -> c .: "id" >>= decodeSha) commit


-- | A user object's login (@GET /user@, authors, reviewers).
decodeLogin :: Value -> Parser Login
decodeLogin = withObject "User" $ \o -> do
    login <- o .: "login"
    when (T.null login) $ fail "login: empty"
    pure $ Login login


-- | @GET /version@.
decodeServerVersion :: Value -> Parser ServerVersion
decodeServerVersion = withObject "ServerVersion" $ fmap ServerVersion . (.: "version")


-- | A package version (@GET /packages/{owner}@,
-- @GET /packages/{owner}/{type}/{name}/{version}@): its name, version and
-- when it was made.
decodePackage :: Value -> Parser PackageEntry
decodePackage = withObject "Package" $ \o -> do
    name <- PackageName <$> o .: "name"
    version <- PackageVersion <$> o .: "version"
    created <- o .: "created_at" >>= decodeTime
    pure PackageEntry {name, version, created}


-- | The account's quota (@GET /user/quota@): @used.size.assets.packages.all@,
-- and every rule of its groups (@groups[].rules[]@: @limit@, @subjects@).
decodeQuota :: Value -> Parser Quota
decodeQuota = withObject "QuotaInfo" $ \o -> do
    used <- o .: "used"
    packagesUsed <-
        withObject "QuotaUsed" (.: "size") used
            >>= withObject "QuotaUsedSize" (.: "assets")
            >>= withObject "QuotaUsedSizeAssets" (.: "packages")
            >>= withObject "QuotaUsedSizeAssetsPackages" (\p -> p .: "all" >>= natural "all")
    groups <- nullableList o "groups" $ withObject "QuotaGroup" $ \g -> nullableList g "rules" decodeRule
    pure Quota {packagesUsed, limits = concat groups}
  where
    decodeRule = withObject "QuotaRuleInfo" $ \r -> do
        limit <- r .: "limit"
        subjects <- nullableList r "subjects" Aeson.parseJSON
        pure QuotaLimit {limit, subjects}


-- | A time in the forge's RFC 3339 form.
decodeTime :: Text -> Parser UTCTime
decodeTime = Aeson.parseJSON . String


-- | A count or line number, refusing a negative value by field name.
natural :: Aeson.Key -> Integer -> Parser Natural
natural key n
    | n < 0 = fail $ show key <> ": negative value " <> show n
    | otherwise = pure $ fromInteger n


-- | A full commit id.
decodeSha :: Text -> Parser Sha
decodeSha = either (fail . T.unpack) pure . mkSha


-- | A list field the forge may send as @null@ (Go's nil slice) or leave
-- out: both mean empty.
nullableList :: Object -> Aeson.Key -> (Value -> Parser a) -> Parser [a]
nullableList o key decode =
    o .:? key >>= \case
        Nothing -> pure []
        Just (Array items) -> traverse decode $ toList items
        Just other -> Aeson.typeMismatch "array or null" other


-- | An event's spelling on the wire: Forgejo's @ReviewStateType@
-- (@modules/structs/pull_review.go@). The forge turns any spelling it does
-- not know into a pending review without an error, so this is the one
-- place the spellings live; a test ties each to the state it reads back.
eventWire :: ReviewEvent -> Text
eventWire = \case
    Approve -> "APPROVED"
    RequestChanges -> "REQUEST_CHANGES"
    Comment -> "COMMENT"


-- | @POST /repos/{owner}/{repo}/pulls/{index}/reviews@ for a pending
-- review. A comment goes on a new-file line (@new_position@) or a removed
-- one (@old_position@), the other 0; a range is its first line and the
-- lines after it (@extra_lines_count@).
encodeNewReview :: NewReview -> Value
encodeNewReview review =
    object
        [ "event" .= ("PENDING" :: Text)
        , "body" .= review.body
        , "commit_id" .= renderSha review.commit
        , "comments" .= map comment review.comments
        ]
  where
    comment c =
        let line = positionLine c.at
            (new, old) = case positionSide c.at of
                NewSide -> (line, 0)
                OldSide -> (0, line)
         in object
                [ "path" .= positionPath c.at
                , "body" .= c.body
                , "new_position" .= new
                , "old_position" .= old
                , "extra_lines_count" .= positionExtraLines c.at
                ]


-- | @POST /repos/{owner}/{repo}/pulls/{index}/reviews/{id}@: submit a
-- pending review with its event and body.
encodeSubmission :: ReviewEvent -> Text -> Value
encodeSubmission event body = object ["event" .= eventWire event, "body" .= body]


-- | @POST /repos/{owner}/{repo}/releases@: published and stable, the tag
-- made at the target branch's tip.
encodeNewRelease :: NewRelease -> Value
encodeNewRelease new =
    object
        [ "tag_name" .= new.tag.unTag
        , "target_commitish" .= new.target.unBranchName
        , "name" .= new.title
        , "body" .= new.body
        , "draft" .= False
        , "prerelease" .= False
        ]


-- | @PATCH /repos/{owner}/{repo}/releases/{id}@ with the title and body
-- only, so nothing else about the release changes.
encodeReleaseEdit :: ReleaseEdit -> Value
encodeReleaseEdit edit = object ["name" .= edit.title, "body" .= edit.body]


-- | @POST /repos/{owner}/{repo}/pulls@ (Forgejo's
-- @CreatePullRequestOption@): the head as @owner:branch@, which the forge
-- resolves to that user's fork of the base repository. The option has no
-- draft field; the title carries it.
encodeNewPull :: NewPull -> Value
encodeNewPull new =
    object
        [ "head" .= (new.headOwner.unLogin <> ":" <> new.headBranch.unBranchName)
        , "base" .= new.base.unBranchName
        , "title" .= new.title
        , "body" .= new.body
        ]


-- | @PATCH /repos/{owner}/{repo}/pulls/{index}@ with the title only: the
-- forge leaves every field it is not sent as it was (and ignores an empty
-- title, so callers never send one).
encodeTitleEdit :: Text -> Value
encodeTitleEdit title = object ["title" .= title]


-- | @POST /repos/{owner}/{repo}/issues/{index}/comments@.
encodeNewComment :: Text -> Value
encodeNewComment body = object ["body" .= body]


-- | @POST /repos/{owner}/{repo}/pulls/{index}/requested_reviewers@: users
-- only, no teams.
encodeReviewRequest :: [Login] -> Value
encodeReviewRequest users = object ["reviewers" .= map (.unLogin) users]


-- | @POST /repos/{owner}/{repo}/pulls/{index}/reviews/{id}/dismissals@:
-- the message, and only this review (@priors@ false).
encodeDismissal :: Text -> Value
encodeDismissal message = object ["message" .= message, "priors" .= False]
