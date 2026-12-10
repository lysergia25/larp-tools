{- | Which failed requests are tried again. Only reads are: a write that
timed out may still have happened, and sending it again could post a
review or a release twice. A Cloudflare challenge is never retried; it
will not pass on a second try.
-}
module LarpTools.Forge.Http.Retry
    ( retryReply
    , retryException
    , defaultRetryPolicy
    ) where

import Control.Exception (SomeException, fromException)
import Control.Retry (RetryPolicyM, exponentialBackoff, limitRetries)
import Network.HTTP.Types (Method, ResponseHeaders, methodGet, methodHead)

import Network.HTTP.Client qualified as Http
import Network.HTTP.Req qualified as Req

import LarpTools.Forge.Http.Status (Reply (..), isChallenge)


-- | Retry a reply, by its status and headers: a read that got a gateway
-- error (502, 503, 504) without Cloudflare's challenge header. (req's judge
-- sees no body, so a challenge known only by its body is retried; it fails
-- the same way each time and is classified after the last try.)
retryReply :: Method -> Int -> ResponseHeaders -> Bool
retryReply method status headers =
    isRead method
        && status `elem` [502, 503, 504]
        && not (isChallenge Reply {status, headers, body = ""})


-- | Retry an exception: a read whose connection failed or timed out.
retryException :: Method -> SomeException -> Bool
retryException method e = isRead method && transient
  where
    -- req may hand over http-client's exception bare or wrapped in its own.
    transient = case (fromException e, fromException e) of
        (Just vanilla, _) -> transientHttp vanilla
        (_, Just (Req.VanillaHttpException vanilla)) -> transientHttp vanilla
        _ -> False
    transientHttp = \case
        Http.HttpExceptionRequest _ content -> case content of
            Http.ConnectionTimeout -> True
            Http.ResponseTimeout -> True
            Http.ConnectionFailure _ -> True
            Http.NoResponseDataReceived -> True
            _ -> False
        Http.InvalidUrlException _ _ -> False


-- | GET and HEAD.
isRead :: Method -> Bool
isRead method = method `elem` [methodGet, methodHead]


-- | Two retries, half a second then a second later: longer than the
-- spacing between requests, and few, so a failing host gets few calls.
defaultRetryPolicy :: RetryPolicyM IO
defaultRetryPolicy = exponentialBackoff 500_000 <> limitRetries 2
