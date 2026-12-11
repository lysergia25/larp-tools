{-# LANGUAGE TypeFamilies #-}

{- | Writing reviews: create one pending (only its author sees it), then
submit it with an event. A function without this effect cannot post.
-}
module LarpTools.Forge.Effect.ReviewWrites
    ( ReviewWrites (..)
    , createPendingReview
    , submitReview
    , runReviewWritesHttp
    , runReviewWritesForgejo
    , runReviewWritesGitHub
    , runReviewWritesRefused
    ) where

import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Aeson qualified as Aeson
import Data.Text qualified as T

import LarpTools.Forge.Effect.Internal (readGitHubReview)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, clientForge, postOne)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Review (NewReview, Review, ReviewEvent, ReviewId (..))
import LarpTools.Forge.Types (ApiPath, ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeReview, encodeNewReview, encodeSubmission)
import LarpTools.Log (Log)

import LarpTools.Forge.Wire.GitHub qualified as GitHub


-- | The review writes.
data ReviewWrites :: Effect where
    CreatePendingReview :: RepoRef -> ForgeNumber -> NewReview -> ReviewWrites m (Either ApiFailure Review)
    SubmitReview :: RepoRef -> ForgeNumber -> ReviewId -> ReviewEvent -> Text -> ReviewWrites m (Either ApiFailure Review)


type instance DispatchOf ReviewWrites = Dynamic


-- | Create a pending review with its comments. If we already have a
-- pending review on the pull request, the forge adds to that one instead,
-- so callers check first.
createPendingReview :: (ReviewWrites :> es) => RepoRef -> ForgeNumber -> NewReview -> Eff es (Either ApiFailure Review)
createPendingReview repo number review = send $ CreatePendingReview repo number review


-- | Submit a pending review with an event and its body. The forge files
-- it under the head at the moment of submitting.
submitReview
    :: (ReviewWrites :> es) => RepoRef -> ForgeNumber -> ReviewId -> ReviewEvent -> Text -> Eff es (Either ApiFailure Review)
submitReview repo number review event body = send $ SubmitReview repo number review event body


-- | Write to the client's forge.
runReviewWritesHttp :: (IOE :> es, Log :> es) => Client -> Eff (ReviewWrites : es) a -> Eff es a
runReviewWritesHttp client = case clientForge client of
    Forgejo -> runReviewWritesForgejo client
    GitHub -> runReviewWritesGitHub client


-- | Write to a Forgejo host.
runReviewWritesForgejo :: (IOE :> es, Log :> es) => Client -> Eff (ReviewWrites : es) a -> Eff es a
runReviewWritesForgejo client = interpret_ $ \case
    CreatePendingReview repo number review ->
        postOne client (reviewsPath repo number []) (encodeNewReview review) decodeReview
    SubmitReview repo number review event body ->
        postOne client (reviewsPath repo number [T.pack $ show review.unReviewId]) (encodeSubmission event body) decodeReview


-- | Write to GitHub: a review created without an event is pending; it is
-- submitted at @reviews/{id}/events@. Each answer is read back whole
-- (with its comment count), as Forgejo answers.
runReviewWritesGitHub :: (IOE :> es, Log :> es) => Client -> Eff (ReviewWrites : es) a -> Eff es a
runReviewWritesGitHub client = interpret_ $ \case
    CreatePendingReview repo number review ->
        postOne client (reviewsPath repo number []) (GitHub.encodeNewReview review) reviewIdOf >>= \case
            Left failure -> pure $ Left failure
            Right rid -> readGitHubReview client repo number rid
    SubmitReview repo number review event body ->
        postOne client (reviewsPath repo number [T.pack $ show review.unReviewId, "events"]) (GitHub.encodeSubmission event body) (const $ pure ()) >>= \case
            Left failure -> pure $ Left failure
            Right () -> readGitHubReview client repo number review
  where
    reviewIdOf = Aeson.withObject "PullRequestReview" $ fmap ReviewId . (Aeson..: "id")


-- | Send nothing: every write fails as forbidden. A dry run runs with
-- this, so it cannot post even if the command tried to.
runReviewWritesRefused :: Eff (ReviewWrites : es) a -> Eff es a
runReviewWritesRefused = interpret_ $ \case
    CreatePendingReview repo number _ -> pure $ Left $ refused $ reviewsPath repo number []
    SubmitReview repo number review _ _ ->
        pure $ Left $ refused $ reviewsPath repo number [T.pack $ show review.unReviewId]
  where
    refused path = Forbidden path "dry run: no write is sent"


reviewsPath :: RepoRef -> ForgeNumber -> [Text] -> ApiPath
reviewsPath repo number rest =
    apiPath $ repoSegments repo <> ["pulls", T.pack $ show number.unForgeNumber, "reviews"] <> rest
