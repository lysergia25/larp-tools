{- | Text the tool posts as a body (a review's, a comment's, a pull
request's): whether a file holds one, and how a body is compared after the
forge stored it.
-}
module LarpTools.Body
    ( usableBody
    , normalizeBody
    ) where

import Data.Text (Text)

import Data.Text qualified as T


-- | A body file's text, if it has something to post.
usableBody :: Text -> Maybe Text
usableBody text
    | T.null (T.strip text) = Nothing
    | otherwise = Just text


-- | Text as compared after a round trip: no carriage returns, no trailing
-- spaces on a line, no blank lines at either end.
normalizeBody :: Text -> Text
normalizeBody =
    T.intercalate "\n"
        . dropEndWhile T.null
        . dropWhile T.null
        . map T.stripEnd
        . T.splitOn "\n"
        . T.replace "\r" ""
  where
    dropEndWhile p = reverse . dropWhile p . reverse
