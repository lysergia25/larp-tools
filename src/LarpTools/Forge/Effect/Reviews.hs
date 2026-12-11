{-# LANGUAGE TypeFamilies #-}

-- | Reading the reviews of a pull request and their diff-line comments.
module LarpTools.Forge.Effect.Reviews
    ( Reviews (..)
    , listReviews
    , getReview
    , listReviewComments
    , runReviewsHttp
    , runReviewsForgejo
    , runReviewsGitHub
    ) where

import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Forge.Effect.Internal (readGitHubReview)
import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, clientForge, getOne, getPages)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Review (Review, ReviewComment, ReviewId (..))
import LarpTools.Forge.Types (ApiPath, ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeReview, decodeReviewComment)
import LarpTools.Log (Log)

import LarpTools.Forge.Wire.GitHub qualified as GitHub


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


-- | Answer from the client's forge.
runReviewsHttp :: (IOE :> es, Log :> es) => Client -> Eff (Reviews : es) a -> Eff es a
runReviewsHttp client = case clientForge client of
    Forgejo -> runReviewsForgejo client
    GitHub -> runReviewsGitHub client


-- | Answer from a Forgejo host.
runReviewsForgejo :: (IOE :> es, Log :> es) => Client -> Eff (Reviews : es) a -> Eff es a
runReviewsForgejo client = interpret_ $ \case
    ListReviews repo number -> getPages client (reviewsPath repo number []) [] decodeReview
    GetReview repo number review -> getOne client (reviewsPath repo number [idText review]) [] decodeReview
    ListReviewComments repo number review ->
        getPages client (reviewsPath repo number [idText review, "comments"]) [] decodeReviewComment


-- | Answer from GitHub, whose reviews carry no count of their diff-line
-- comments: the listing counts the pull request's comments by review
-- (one more listing), and one review its own. Review requests are not
-- reviews on GitHub: they are the pull request's @requested_reviewers@.
-- A review's comments are the pull request's comments of that review:
-- the per-review listing is GitHub's "Legacy Review Comment", which
-- names no @line@, @side@ or @subject_type@.
runReviewsGitHub :: (IOE :> es, Log :> es) => Client -> Eff (Reviews : es) a -> Eff es a
runReviewsGitHub client = interpret_ $ \case
    ListReviews repo number -> runExceptT $ do
        owners <- ExceptT $ getPages client (pullCommentsPath repo number) [] GitHub.decodeReviewCommentCount
        let counts = Map.fromListWith (+) [(r, 1) | Just r <- owners]
        ExceptT $ getPages client (reviewsPath repo number []) [] $ GitHub.decodeReview (\r -> Map.findWithDefault 0 r counts)
    GetReview repo number review -> readGitHubReview client repo number review
    ListReviewComments repo number review ->
        fmap catMaybes <$> getPages client (pullCommentsPath repo number) [] (GitHub.decodeReviewCommentOf review)


pullCommentsPath :: RepoRef -> ForgeNumber -> ApiPath
pullCommentsPath repo number =
    apiPath $ repoSegments repo <> ["pulls", T.pack $ show number.unForgeNumber, "comments"]


reviewsPath :: RepoRef -> ForgeNumber -> [Text] -> ApiPath
reviewsPath repo number rest =
    apiPath $ repoSegments repo <> ["pulls", T.pack $ show number.unForgeNumber, "reviews"] <> rest


idText :: ReviewId -> Text
idText = T.pack . show . (.unReviewId)
