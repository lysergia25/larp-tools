{- | SHA-256 digests: of files, of downloads as they stream, and as release
notes and checksum files write them (64 hex digits, either case).
-}
module LarpTools.Release.Sha256
    ( Sha256
    , parseSha256
    , renderSha256
    , renderSha256Upper
    , sha256Strict
    , Hashing
    , startHashing
    , feedHashing
    , finishHashing
    ) where

import Data.ByteString (ByteString)
import Data.Text (Text)

import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Base16 qualified as Base16
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE


-- | A SHA-256 digest: 32 bytes.
newtype Sha256 = Sha256 ByteString
    deriving stock (Eq, Ord)


-- | Shown as its lowercase hex, so test failures read like checksum files.
instance Show Sha256 where
    show = T.unpack . renderSha256


-- | 64 hex digits, upper or lower case (upstream's notes write upper case,
-- @sha256sum@ lower).
parseSha256 :: Text -> Either Text Sha256
parseSha256 raw
    | T.length raw /= 64 = Left $ "not a SHA-256 (64 hex digits): " <> raw
    | otherwise =
        either (const $ Left $ "not a SHA-256 (64 hex digits): " <> raw) (Right . Sha256) $
            Base16.decode $
                TE.encodeUtf8 $
                    T.toLower raw


-- | Lowercase hex, as @sha256sum@ prints it.
renderSha256 :: Sha256 -> Text
renderSha256 (Sha256 bytes) = TE.decodeUtf8 $ Base16.encode bytes


-- | Uppercase hex, as upstream's release notes print it.
renderSha256Upper :: Sha256 -> Text
renderSha256Upper = T.toUpper . renderSha256


-- | The digest of some bytes held in memory.
sha256Strict :: ByteString -> Sha256
sha256Strict = Sha256 . SHA256.hash


-- | A digest being computed over bytes that arrive in pieces.
newtype Hashing = Hashing SHA256.Ctx


-- | No bytes yet.
startHashing :: Hashing
startHashing = Hashing SHA256.init


-- | The next piece.
feedHashing :: Hashing -> ByteString -> Hashing
feedHashing (Hashing ctx) chunk
    | BS.null chunk = Hashing ctx
    | otherwise = Hashing $ SHA256.update ctx chunk


-- | The digest of every piece fed.
finishHashing :: Hashing -> Sha256
finishHashing (Hashing ctx) = Sha256 $ SHA256.finalize ctx
