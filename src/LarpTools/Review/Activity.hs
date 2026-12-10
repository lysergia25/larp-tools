{- | Others' activity on a thread since a body was written: what a person
posting there must have read first. @review post@ and @comment@ both
refuse to post past unread activity (unless @--seen-after@ covers it).
-}
module LarpTools.Review.Activity
    ( ActivityItem (..)
    , activityItems
    , reviewsToRead
    , unreadActivity
    , describeActivity
    , floorSeconds
    ) where

import Data.Foldable (toList)
import Data.List (sortOn)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (UTCTime (..))

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import LarpTools.Forge.Issue (IssueComment (..))
import LarpTools.Forge.Review (Review (..), ReviewComment (..), ReviewId, ReviewState (..), Reviewer (..))
import LarpTools.Forge.Types (Login (..), renderTimestamp)


-- | A comment, review or diff-line comment by someone.
data ActivityItem = ActivityItem
    { author :: Login
    , at :: UTCTime
    , text :: Text
    , url :: Text
    }
    deriving stock (Eq, Show)


-- | Every submitted item, oldest first. Pending reviews and review
-- requests are not activity.
activityItems :: [IssueComment] -> [Review] -> [ReviewComment] -> [ActivityItem]
activityItems comments reviews lineComments =
    sortOn (.at) $
        [ActivityItem c.author c.createdAt c.body c.url | c <- comments]
            <> [ ActivityItem who t r.body r.url
               | r <- reviews
               , r.state `elem` [Approved, ChangesRequested, Commented]
               , ByUser who <- [r.reviewer]
               , Just t <- [r.submittedAt]
               ]
            <> [ActivityItem c.author c.createdAt c.body c.url | c <- lineComments]


-- | Others' reviews with diff-line comments: their comments are activity
-- too.
reviewsToRead :: Login -> [Review] -> [ReviewId]
reviewsToRead me reviews = [r.reviewId | r <- reviews, r.reviewer /= ByUser me, r.codeComments > 0]


-- | Others' items at or after the time the body was written, unless every
-- one is at or before the time the poster has read up to.
unreadActivity :: Login -> UTCTime -> Maybe UTCTime -> [ActivityItem] -> Maybe (NonEmpty ActivityItem)
unreadActivity me written seen items = case NE.nonEmpty [i | i <- items, i.author /= me, i.at >= written] of
    Nothing -> Nothing
    Just new
        | Just s <- seen, maximum (fmap (.at) new) <= s -> Nothing
        | otherwise -> Just new


-- | Lines for a person: how many, what to do, then each item (author,
-- time, URL, and the text's start on one line).
describeActivity :: Text -> NonEmpty ActivityItem -> [Text]
describeActivity what items =
    ( T.pack (show $ length items)
        <> " comment(s) or review(s) by others since the body file was written;"
        <> " read them, then rerun with --seen-after <time of the newest>; not "
        <> what
        <> ":"
    )
        : concat
            [ ["  " <> i.author.unLogin <> " " <> renderTimestamp i.at <> " " <> i.url, "    " <> excerpt i.text]
            | i <- toList items
            ]
  where
    excerpt t =
        let one = T.unwords $ T.words t
         in if T.length one > 200 then T.take 200 one <> "..." else one


-- | A file time to whole seconds, as the forge's times are: a body's
-- modification time compared with others' activity.
floorSeconds :: UTCTime -> UTCTime
floorSeconds t = t {utctDayTime = fromInteger $ floor $ utctDayTime t}
