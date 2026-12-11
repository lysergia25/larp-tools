{- | GitHub's rate limits, as a reply states them, and when a read that
hit one is tried again. GitHub answers 403 or 429; with
@x-ratelimit-remaining: 0@ no request may be retried before
@x-ratelimit-reset@ (the primary limit, 5,000 requests an hour), and
after a secondary limit not before @retry-after@ seconds, else a minute
(docs.github.com, "Rate limits for the REST API", "Exceeding the rate
limit"). A read is retried twice at most, each wait doubling the last,
and only when the wait is short; a write never is.
-}
module LarpTools.Forge.RateLimit
    ( RateLimit (..)
    , LimitKind (..)
    , describeRateLimit
    , rateLimitRetry
    , maxRateLimitWait
    , maxRateLimitRetries
    ) where

import Data.Text (Text)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)

import LarpTools.Forge.Types (HttpMethod (..), renderTimestamp)


-- | A limit a request ran into, and the earliest time to try again.
data RateLimit = RateLimit
    { kind :: LimitKind
    , retryAt :: UTCTime
    }
    deriving stock (Eq, Show)


-- | Which of GitHub's limits.
data LimitKind
    = -- | The hourly allowance is spent.
      PrimaryLimit
    | -- | Too many requests too fast, or too much content created.
      SecondaryLimit
    deriving stock (Eq, Show, Bounded, Enum)


-- | For a person: which limit, and when to try again.
describeRateLimit :: RateLimit -> Text
describeRateLimit limit =
    "GitHub's "
        <> ( case limit.kind of
                PrimaryLimit -> "hourly rate limit is spent"
                SecondaryLimit -> "secondary rate limit was hit"
           )
        <> "; try again after "
        <> renderTimestamp limit.retryAt


-- | How long to wait before trying the request again, if at all: only a
-- read, at most 'maxRateLimitRetries' times, the wait the limit states
-- doubled for each retry already made (at least a second), and never
-- longer than 'maxRateLimitWait'.
rateLimitRetry :: HttpMethod -> UTCTime -> Int -> RateLimit -> Maybe NominalDiffTime
rateLimitRetry method now retried limit
    | method /= HttpGet = Nothing
    | retried >= maxRateLimitRetries = Nothing
    | wait > maxRateLimitWait = Nothing
    | otherwise = Just wait
  where
    stated = max 1 $ diffUTCTime limit.retryAt now
    wait = stated * 2 ^ retried


-- | The longest wait a retry makes: two minutes. A longer limit (the
-- hourly one, mostly) fails the request, naming when to try again.
maxRateLimitWait :: NominalDiffTime
maxRateLimitWait = 120


-- | Retries after a rate limit, per request.
maxRateLimitRetries :: Int
maxRateLimitRetries = 2
