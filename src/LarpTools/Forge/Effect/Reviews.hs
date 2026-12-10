{-# LANGUAGE TypeFamilies #-}

-- | Reading the reviews of a pull request and their diff-line comments.
module LarpTools.Forge.Effect.Reviews
    ( Reviews (..)
    , listReviews
    , getReview
    , listReviewComments
    , runReviewsHttp
    ) where

import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, getOne, getPages)
import LarpTools.Forge.Review (Review, ReviewComment, ReviewId (..))
import LarpTools.Forge.Types (ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeReview, decodeReviewComment)
import LarpTools.Log (Log)


-- | The review reads.
data Reviews :: Effect where
    ListReviews :: RepoRef -> ForgeNumber -> Reviews m (Either ApiFailure [Review])
    GetReview :: RepoRef -> ForgeNumber -> ReviewId -> Reviews m (Either ApiFailure Review)
    ListReviewComments :: RepoRef -> ForgeNumber -> ReviewId -> Reviews m (Either ApiFailure [ReviewComment])


type instance DispatchOf Reviews = Dynamic


-- | Every review and review request on a pull request, oldest first. Our
-- own pending review is among them; others' are not.
listReviews :: (Reviews :> es) => RepoRef -> ForgeNumber -> Eff es (Either ApiFailure [Review])
listReviews repo number = send $ ListReviews repo number


-- | One review by id.
getReview :: (Reviews :> es) => RepoRef -> ForgeNumber -> ReviewId -> Eff es (Either ApiFailure Review)
getReview repo number review = send $ GetReview repo number review


-- | A review's comments on diff lines.
listReviewComments
    :: (Reviews :> es) => RepoRef -> ForgeNumber -> ReviewId -> Eff es (Either ApiFailure [ReviewComment])
listReviewComments repo number review = send $ ListReviewComments repo number review


-- | Answer from the forge.
runReviewsHttp :: (IOE :> es, Log :> es) => Client -> Eff (Reviews : es) a -> Eff es a
runReviewsHttp client = interpret_ $ \case
    ListReviews repo number -> getPages client (reviewsPath repo number []) [] decodeReview
    GetReview repo number review -> getOne client (reviewsPath repo number [idText review]) [] decodeReview
    ListReviewComments repo number review ->
        getPages client (reviewsPath repo number [idText review, "comments"]) [] decodeReviewComment
  where
    reviewsPath repo number rest =
        apiPath $ repoSegments repo <> ["pulls", T.pack $ show number.unForgeNumber, "reviews"] <> rest
    idText :: ReviewId -> Text
    idText = T.pack . show . (.unReviewId)
