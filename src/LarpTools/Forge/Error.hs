{- | How a forge request can fail, one type for every operation. A command
wraps 'ApiFailure' in its own error type only where it calls the API.
-}
module LarpTools.Forge.Error
    ( ApiFailure (..)
    , PagingProblem (..)
    , describeApiFailure
    ) where

import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Forge.RateLimit (RateLimit, describeRateLimit)
import LarpTools.Forge.Transport (Transport, describeTransport)
import LarpTools.Forge.Types
    ( ApiPath
    , HostId (..)
    , renderApiPath
    )


-- | Why a request gave no usable answer.
data ApiFailure
    = -- | Cloudflare answered with a challenge page instead of the API.
      ChallengeBlocked HostId
    | -- | 401: the token is missing, wrong or expired.
      Unauthorized ApiPath
    | -- | 403 from the forge itself, with its message.
      Forbidden ApiPath Text
    | NotFound ApiPath
    | -- | 409 or 422: the forge refused the input, with its message.
      Rejected ApiPath Int Text
    | ServerError ApiPath Int
    | -- | Any other status that is not a success, a redirect included: API
      -- requests follow no redirects, so the token stays on the API host.
      UnexpectedStatus ApiPath Int
    | -- | The reply did not decode; names the field and the value.
      Undecodable ApiPath String
    | PagingBroken ApiPath PagingProblem
    | -- | No reply: the connection failed below HTTP.
      Network ApiPath Transport
    | -- | GitHub refused the request for a rate limit (403 or 429).
      RateLimited ApiPath RateLimit
    | -- | A GraphQL answer that holds errors (with HTTP 200), their
      -- messages.
      GraphQLErrors ApiPath [Text]
    | -- | The host's forge has no such operation, such as a generic
      -- package registry on GitHub: what, and on which host.
      Unsupported HostId Text
    deriving stock (Eq, Show)


-- | Why a paged listing could not be trusted to be complete.
data PagingProblem
    = -- | The pages held a different number of entries than
      -- @x-total-count@ announced: expected, then received.
      CountMismatch Int Int
    | -- | A next-page link that leaves the API root; it is not followed.
      ForeignLink Text
    | -- | A page with no entries that still links to a next one.
      EmptyPageWithNext
    | -- | A next link to a page already fetched.
      RepeatedLink Text
    | -- | A search answered @incomplete_results: true@: it timed out and
      -- some matches may be missing.
      SearchIncomplete
    deriving stock (Eq, Show)


-- | One line for a person, naming the path and what to do where there is
-- something to do.
describeApiFailure :: ApiFailure -> Text
describeApiFailure = \case
    ChallengeBlocked host ->
        "Cloudflare challenged the API request to host "
            <> host.unHostId
            <> ". Ask the host's operator to exempt /api/ from challenges;"
            <> " larp-tools will not imitate a browser."
    Unauthorized path -> at path "401 unauthorized: check the token"
    Forbidden path msg -> at path $ "403 forbidden: " <> msg
    NotFound path -> at path "404 not found"
    Rejected path code msg -> at path $ tshow code <> " rejected: " <> msg
    ServerError path code -> at path $ tshow code <> " server error"
    UnexpectedStatus path code -> at path $ "unexpected status " <> tshow code
    Undecodable path why -> at path $ "reply did not decode: " <> T.pack why
    PagingBroken path problem -> at path $ "paging broken: " <> describePaging problem
    Network path transport -> at path $ describeTransport transport
    RateLimited path limit -> at path $ describeRateLimit limit
    GraphQLErrors path messages -> at path $ "GraphQL errors: " <> T.intercalate "; " messages
    Unsupported host what -> "host " <> host.unHostId <> ": " <> what
  where
    at path msg = renderApiPath path <> ": " <> msg
    describePaging = \case
        CountMismatch expected got ->
            "x-total-count said " <> tshow expected <> ", pages held " <> tshow got
        ForeignLink link -> "next link leaves the API: " <> link
        EmptyPageWithNext -> "an empty page links to another"
        RepeatedLink link -> "next link repeats a page: " <> link
        SearchIncomplete -> "the search timed out (incomplete_results); try again"
    tshow :: (Show a) => a -> Text
    tshow = T.pack . show
