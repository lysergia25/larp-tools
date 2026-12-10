{- | Turn a reply's status, headers and body into an 'ApiFailure', or
'Nothing' for a success. A Cloudflare challenge is checked before the
status, since it arrives as a 403 or 503 that would otherwise read as the
forge's own.
-}
module LarpTools.Forge.Http.Status
    ( Reply (..)
    , classify
    , isChallenge
    ) where

import Data.Aeson (withObject, (.:))
import Data.Aeson.Types (parseMaybe)
import Data.Text (Text)
import Network.HTTP.Types (ResponseHeaders)

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.CaseInsensitive qualified as CI
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Types (ApiPath, HostId)


-- | A reply as received, before any decoding.
data Reply = Reply
    { status :: Int
    , headers :: ResponseHeaders
    , body :: LBS.ByteString
    }
    deriving stock (Show)


-- | The failure a reply stands for, if any. Redirects count as failures:
-- API requests do not follow them.
classify :: HostId -> ApiPath -> Reply -> Maybe ApiFailure
classify host path reply
    | isChallenge reply = Just $ ChallengeBlocked host
    | code >= 200 && code < 300 = Nothing
    | code == 401 = Just $ Unauthorized path
    | code == 403 = Just $ Forbidden path message
    | code == 404 = Just $ NotFound path
    | code `elem` [409, 422] = Just $ Rejected path code message
    | code >= 500 && code < 600 = Just $ ServerError path code
    | otherwise = Just $ UnexpectedStatus path code
  where
    code = reply.status
    message = forgeMessage reply.body


-- | Whether Cloudflare answered instead of the forge: the
-- @cf-mitigated: challenge@ header, which Cloudflare documents on every
-- challenge page; or, should a proxy drop it, an HTML body carrying the
-- challenge script's markers.
isChallenge :: Reply -> Bool
isChallenge reply = mitigated || (html && markers)
  where
    mitigated =
        any
            (\(name, value) -> name == "cf-mitigated" && CI.mk value == "challenge")
            reply.headers
    html =
        any
            (\(name, value) -> name == "content-type" && "text/html" `BS.isPrefixOf` CI.foldCase value)
            reply.headers
    markers =
        any
            (`BS.isInfixOf` LBS.toStrict reply.body)
            ["/cdn-cgi/challenge-platform/", "_cf_chl_opt"]


-- | The forge's JSON error message, or the start of the body as text.
forgeMessage :: LBS.ByteString -> Text
forgeMessage raw =
    case Aeson.decode raw >>= parseMaybe (withObject "error" (.: "message")) of
        Just msg -> msg
        Nothing -> TE.decodeUtf8With TE.lenientDecode $ LBS.toStrict $ LBS.take 200 raw
