{-# LANGUAGE TypeFamilies #-}

{- | Downloading public files, such as release assets, by URL. Downloads
never carry the token: an asset's URL may redirect to storage on another
host ("LarpTools.Forge.Http".'download').
-}
module LarpTools.Forge.Effect.Downloads
    ( Downloads (..)
    , fetchBytes
    , downloadToFile
    , hashDownload
    , runDownloadsHttp
    ) where

import Data.ByteString (ByteString)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import Numeric.Natural (Natural)
import System.IO (IOMode (WriteMode), withBinaryFile)

import Data.ByteString qualified as BS
import Data.Text qualified as T

import LarpTools.Forge.Http (Client, DownloadFailure (..), DownloadUrl, download)
import LarpTools.Log (Log)
import LarpTools.Release.Sha256 (Sha256, feedHashing, finishHashing, startHashing)


-- | The downloads.
data Downloads :: Effect where
    FetchBytes :: DownloadUrl -> Natural -> Downloads m (Either DownloadFailure ByteString)
    DownloadToFile :: DownloadUrl -> FilePath -> Downloads m (Either DownloadFailure ())
    HashDownload :: DownloadUrl -> Downloads m (Either DownloadFailure Sha256)


type instance DispatchOf Downloads = Dynamic


-- | A small file's bytes, refusing one over the limit (in bytes), such as
-- a checksum file.
fetchBytes :: (Downloads :> es) => DownloadUrl -> Natural -> Eff es (Either DownloadFailure ByteString)
fetchBytes url limit = send $ FetchBytes url limit


-- | Write a file's bytes to a path, replacing what is there.
downloadToFile :: (Downloads :> es) => DownloadUrl -> FilePath -> Eff es (Either DownloadFailure ())
downloadToFile url path = send $ DownloadToFile url path


-- | The SHA-256 of a file's bytes, kept nowhere.
hashDownload :: (Downloads :> es) => DownloadUrl -> Eff es (Either DownloadFailure Sha256)
hashDownload = send . HashDownload


-- | Download from the hosts, with the client's User-Agent and spacing.
runDownloadsHttp :: (IOE :> es, Log :> es) => Client -> Eff (Downloads : es) a -> Eff es a
runDownloadsHttp client = interpret_ $ \case
    FetchBytes url limit -> download client url $ \next ->
        let go acc size = do
                chunk <- next
                let size' = size + fromIntegral (BS.length chunk)
                case () of
                    _
                        | BS.null chunk -> pure $ Right $ BS.concat $ reverse acc
                        | size' > limit -> pure $ Left $ "larger than " <> T.pack (show limit) <> " bytes"
                        | otherwise -> go (chunk : acc) size'
         in go [] (0 :: Natural)
    DownloadToFile url path -> download client url $ \next ->
        withBinaryFile path WriteMode $ \handle ->
            let go = do
                    chunk <- next
                    if BS.null chunk then pure $ Right () else BS.hPut handle chunk >> go
             in go
    HashDownload url -> download client url $ \next ->
        let go hashing = do
                chunk <- next
                if BS.null chunk then pure $ Right $ finishHashing hashing else go $ feedHashing hashing chunk
         in go startHashing
