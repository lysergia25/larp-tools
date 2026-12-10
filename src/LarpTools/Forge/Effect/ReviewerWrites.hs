{-# LANGUAGE TypeFamilies #-}

{- | Managing who reviews a pull request: ask users for a review, and
dismiss a review. A function without this effect cannot do either.
Neither is retried ("LarpTools.Forge.Http").
-}
module LarpTools.Forge.Effect.ReviewerWrites
    ( ReviewerWrites (..)
    , requestReviewers
    , dismissReview
    , runReviewerWritesHttp
    , runReviewerWritesRefused
    ) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Aeson qualified as Aeson
import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, postOne)
import LarpTools.Forge.Review (Review, ReviewId (..))
import LarpTools.Forge.Types (ApiPath, ForgeNumber (..), Login, RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeReview, encodeDismissal, encodeReviewRequest)
import LarpTools.Log (Log)


-- | The reviewer writes.
data ReviewerWrites :: Effect where
    RequestReviewers :: RepoRef -> ForgeNumber -> NonEmpty Login -> ReviewerWrites m (Either ApiFailure [Review])
    DismissReview :: RepoRef -> ForgeNumber -> ReviewId -> Text -> ReviewerWrites m (Either ApiFailure Review)


type instance DispatchOf ReviewerWrites = Dynamic


-- | Ask users for a review. The forge answers with the requests it made;
-- a user already asked is skipped and missing from the answer.
requestReviewers :: (ReviewerWrites :> es) => RepoRef -> ForgeNumber -> NonEmpty Login -> Eff es (Either ApiFailure [Review])
requestReviewers repo number users = send $ RequestReviewers repo number users


-- | Dismiss an approval or a change request, with a message. The forge
-- lets only the repository's admins dismiss (403 otherwise).
dismissReview :: (ReviewerWrites :> es) => RepoRef -> ForgeNumber -> ReviewId -> Text -> Eff es (Either ApiFailure Review)
dismissReview repo number review message = send $ DismissReview repo number review message


-- | Write to the forge.
runReviewerWritesHttp :: (IOE :> es, Log :> es) => Client -> Eff (ReviewerWrites : es) a -> Eff es a
runReviewerWritesHttp client = interpret_ $ \case
    RequestReviewers repo number users ->
        postOne client (requestPath repo number) (encodeReviewRequest $ toList users) $
            Aeson.withArray "PullReviewList" (traverse decodeReview . toList)
    DismissReview repo number review message ->
        postOne client (dismissPath repo number review) (encodeDismissal message) decodeReview


-- | Send nothing: every write fails as forbidden. A dry run runs with
-- this.
runReviewerWritesRefused :: Eff (ReviewerWrites : es) a -> Eff es a
runReviewerWritesRefused = interpret_ $ \case
    RequestReviewers repo number _ -> pure $ Left $ refused $ requestPath repo number
    DismissReview repo number review _ -> pure $ Left $ refused $ dismissPath repo number review
  where
    refused path = Forbidden path "dry run: no write is sent"


requestPath :: RepoRef -> ForgeNumber -> ApiPath
requestPath repo number = apiPath $ pullSegments repo number <> ["requested_reviewers"]


dismissPath :: RepoRef -> ForgeNumber -> ReviewId -> ApiPath
dismissPath repo number review =
    apiPath $ pullSegments repo number <> ["reviews", T.pack $ show review.unReviewId, "dismissals"]


pullSegments :: RepoRef -> ForgeNumber -> [Text]
pullSegments repo number = repoSegments repo <> ["pulls", T.pack $ show number.unForgeNumber]
