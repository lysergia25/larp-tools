{-# LANGUAGE TypeFamilies #-}

-- | Reading the reviews of a pull request.
module LarpTools.Forge.Effect.Reviews
    ( Reviews (..)
    , listReviews
    , runReviewsHttp
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, getPages)
import LarpTools.Forge.Review (Review)
import LarpTools.Forge.Types (ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire (decodeReview)
import LarpTools.Log (Log)


-- | The review operations.
data Reviews :: Effect where
    ListReviews :: RepoRef -> ForgeNumber -> Reviews m (Either ApiFailure [Review])


type instance DispatchOf Reviews = Dynamic


-- | Every review and review request on a pull request, oldest first.
listReviews :: (Reviews :> es) => RepoRef -> ForgeNumber -> Eff es (Either ApiFailure [Review])
listReviews repo number = send $ ListReviews repo number


-- | Answer from the forge.
runReviewsHttp :: (IOE :> es, Log :> es) => Client -> Eff (Reviews : es) a -> Eff es a
runReviewsHttp client = interpret_ $ \case
    ListReviews repo number ->
        getPages
            client
            (apiPath $ repoSegments repo <> ["pulls", T.pack $ show number.unForgeNumber, "reviews"])
            []
            decodeReview
