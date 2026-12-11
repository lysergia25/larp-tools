{- | What the effects' interpreters share: path pieces, and the reads
GitHub's interpreters make to answer with the same shapes as Forgejo's
(a review with its diff-line comment count). Only
"LarpTools.Forge.Effect" modules import it.
-}
module LarpTools.Forge.Effect.Internal
    ( numberText
    , idText
    , pullSegments
    , readGitHubReview
    , unsupported
    ) where

import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.Text (Text)
import Effectful (Eff, IOE, (:>))

import Data.Text qualified as T

import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http (Client, clientHostId, getOne, getPages)
import LarpTools.Forge.Review (Review, ReviewId (..))
import LarpTools.Forge.Types (ForgeNumber (..), RepoRef, apiPath, repoSegments)
import LarpTools.Forge.Wire.GitHub (decodeReview, decodeReviewCommentCount)
import LarpTools.Log (Log)


-- | A number as a path segment.
numberText :: ForgeNumber -> Text
numberText number = T.pack $ show number.unForgeNumber


-- | An id as a path segment.
idText :: (Show a) => a -> Text
idText = T.pack . show


-- | @repos/<owner>/<name>/pulls/<number>@.
pullSegments :: RepoRef -> ForgeNumber -> [Text]
pullSegments repo number = repoSegments repo <> ["pulls", numberText number]


-- | One review on GitHub with its diff-line comment count, which GitHub's
-- review does not carry: the review, and its comments counted.
readGitHubReview
    :: (IOE :> es, Log :> es)
    => Client
    -> RepoRef
    -> ForgeNumber
    -> ReviewId
    -> Eff es (Either ApiFailure Review)
readGitHubReview client repo number review = runExceptT $ do
    let path rest = apiPath $ pullSegments repo number <> ["reviews", idText review.unReviewId] <> rest
    comments <- ExceptT $ getPages client (path ["comments"]) [] decodeReviewCommentCount
    ExceptT $ getOne client (path []) [] $ decodeReview (const $ fromIntegral $ length comments)


-- | The answer of an operation the host's forge does not have.
unsupported :: Client -> Text -> Either ApiFailure a
unsupported client what = Left $ Unsupported (clientHostId client) what
