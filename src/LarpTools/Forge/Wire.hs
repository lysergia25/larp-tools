{- | Decoders from the forge's JSON into the closed types of
"LarpTools.Forge.Pull", "LarpTools.Forge.Review" and
"LarpTools.Forge.Release". The forge's schema marks no field required, so
each decoder states what it needs; a missing field, an unknown enum value
or an impossible combination fails with the field and value named. Fields
the tool does not use are ignored, so new server fields do not break it.

These are functions rather than 'Data.Aeson.FromJSON' instances: the
domain types stay free of one wire format.
-}
module LarpTools.Forge.Wire
    ( decodePull
    , decodeReview
    , decodeRelease
    , decodeLogin
    , decodeServerVersion
    ) where

import Control.Monad (when)
import Data.Aeson (Object, Value (..), withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

import Data.Aeson.Types qualified as Aeson
import Data.Text qualified as T

import LarpTools.Forge.Pull
    ( BranchHead (..)
    , Head (..)
    , PrState (..)
    , PullRequest (..)
    )
import LarpTools.Forge.Release
    ( Asset (..)
    , AssetName (..)
    , Channel (..)
    , Publication (..)
    , Release (..)
    )
import LarpTools.Forge.Review
    ( Review (..)
    , ReviewId (..)
    , ReviewState (..)
    , Reviewer (..)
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
    )


-- | A pull request (@GET /repos/{owner}/{repo}/pulls/{index}@ and the
-- listing).
decodePull :: Value -> Parser PullRequest
decodePull = withObject "PullRequest" $ \o -> do
    number <- ForgeNumber <$> o .: "number"
    title <- o .: "title"
    author <- o .: "user" >>= decodeLogin
    state <- prState =<< ((,) <$> o .: "state" <*> o .: "merged")
    headInfo <- o .: "head" >>= decodeHead
    baseRef <- o .: "base" >>= withObject "base" (fmap BranchName . (.: "ref"))
    locked <- o .: "is_locked"
    mergeable <- o .: "mergeable"
    requestedReviewers <- nullableList o "requested_reviewers" decodeLogin
    labels <- nullableList o "labels" $ withObject "Label" $ fmap LabelName . (.: "name")
    pure
        PullRequest
            { number
            , title
            , author
            , state
            , head = headInfo
            , baseRef
            , locked
            , mergeable
            , requestedReviewers
            , labels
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
    submittedAt <- o .:? "submitted_at" >>= traverse submitted . emptyAsNothing
    pure Review {reviewId, reviewer, state, commit, stale, dismissed, submittedAt}
  where
    -- The forge writes absent strings as "" (Go's zero value).
    emptyAsNothing = \case
        Just "" -> Nothing
        other -> other
    submitted :: Text -> Parser UTCTime
    submitted = Aeson.parseJSON . String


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


-- | A release (@GET /repos/{owner}/{repo}/releases/tags/{tag}@ and the
-- listing).
decodeRelease :: Value -> Parser Release
decodeRelease = withObject "Release" $ \o -> do
    tag <- Tag <$> o .: "tag_name"
    title <- o .: "name"
    body <- o .: "body"
    draft <- o .: "draft"
    pre <- o .: "prerelease"
    assets <- nullableList o "assets" decodeAsset
    pure
        Release
            { tag
            , title
            , body
            , publication = if draft then Draft else Published
            , channel = if pre then PreRelease else Stable
            , assets
            }


-- | A release's attachment.
decodeAsset :: Value -> Parser Asset
decodeAsset = withObject "Attachment" $ \o -> do
    name <- AssetName <$> o .: "name"
    size <- o .: "size"
    when (size < 0) $ fail $ "size: negative value " <> show size
    download <- o .: "browser_download_url"
    pure Asset {name, size = fromInteger size :: Natural, download}


-- | A user object's login (@GET /user@, authors, reviewers).
decodeLogin :: Value -> Parser Login
decodeLogin = withObject "User" $ \o -> do
    login <- o .: "login"
    when (T.null login) $ fail "login: empty"
    pure $ Login login


-- | @GET /version@.
decodeServerVersion :: Value -> Parser ServerVersion
decodeServerVersion = withObject "ServerVersion" $ fmap ServerVersion . (.: "version")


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
