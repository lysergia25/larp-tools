{- | Judging a listing's pages, purely: what a page holds, and whether the
listing ends there, goes on to a next page, or cannot be trusted to be
complete. "LarpTools.Forge.Http" fetches the pages and follows these
verdicts.
-}
module LarpTools.Forge.Http.Paging
    ( Page (..)
    , decodePage
    , PageStep (..)
    , pageStep
    ) where

import Data.Aeson (Value (..))
import Data.Aeson.Types (Parser, parseEither)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List (isPrefixOf)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Network.HTTP.Link (Link, LinkParam (Rel), href, linkParams, parseLinkHeaderBS)
import Network.HTTP.Types (ResponseHeaders)
import Text.Read (readMaybe)
import Text.URI (URI)

import Data.Aeson qualified as Aeson
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Text.URI qualified as URI

import LarpTools.Forge.Error (ApiFailure (..), PagingProblem (..))
import LarpTools.Forge.Types (ApiPath)


-- | One page's entries.
data Page a = Page
    { entries :: [a]
    , slots :: Int
    -- ^ Entries the page held, @null@ ones included: what
    -- @x-total-count@ counts.
    , nulls :: Int
    -- ^ @null@ entries, skipped.
    }
    deriving stock (Eq, Show)


-- | Decode a page's body. A page that is @null@ itself has no entries:
-- the forge answers an empty listing that way, at least for timelines
-- (Go's nil slice).
decodePage :: ApiPath -> (Value -> Parser a) -> LBS.ByteString -> Either ApiFailure (Page a)
decodePage path decode body = do
    values <- first (Undecodable path) $ Aeson.eitherDecode body >>= parseEither slotsOf
    let present = mapMaybe nonNull values
    entries <- first (Undecodable path) $ traverse (parseEither decode) present
    pure Page {entries, slots = length values, nulls = length values - length present}
  where
    slotsOf = \case
        Null -> pure []
        v -> Aeson.withArray "page" (pure . toList) v
    nonNull = \case
        Null -> Nothing
        v -> Just v


-- | Where a listing goes after a page.
data PageStep
    = LastPage
    | NextPage URI
    deriving stock (Eq, Show)


-- | Judge a page from its headers: the API root links may stay under, the
-- pages fetched so far (this one included), how many slots this page
-- held and how many all pages so far held. The listing ends at a page with
-- no @rel="next"@ link, where the count must equal @x-total-count@; a next
-- link is followed only when the page held something, the count has not
-- passed the total, and the link stays under the API root and goes to a
-- page not fetched yet.
pageStep :: URI -> [URI] -> Int -> Int -> ResponseHeaders -> Either PagingProblem PageStep
pageStep apiRoot fetched onPage received headers = case nextLink headers of
    Nothing -> case total of
        Just expected | expected /= received -> Left $ CountMismatch expected received
        _ -> Right LastPage
    Just next
        | onPage == 0 -> Left EmptyPageWithNext
        | Just expected <- total, received > expected -> Left $ CountMismatch expected received
        | not (withinApi next) -> Left $ ForeignLink $ URI.render next
        | next `elem` fetched -> Left $ RepeatedLink $ URI.render next
        | otherwise -> Right $ NextPage next
  where
    total = lookup "x-total-count" headers >>= readMaybe . BC.unpack
    withinApi link =
        URI.uriScheme apiRoot == URI.uriScheme link
            && URI.uriAuthority apiRoot == URI.uriAuthority link
            && pieces apiRoot `isPrefixOf` pieces link
    pieces = maybe [] (toList . snd) . URI.uriPath


-- | The @rel="next"@ target of the @Link@ header, if any.
nextLink :: ResponseHeaders -> Maybe URI
nextLink headers = do
    raw <- lookup "link" headers
    links <- parseLinkHeaderBS raw :: Maybe [Link Text]
    target <- href <$> safeHead (filter isNext links)
    URI.mkURI target
  where
    isNext link = (Rel, "next") `elem` linkParams link
    safeHead = \case
        x : _ -> Just x
        [] -> Nothing
