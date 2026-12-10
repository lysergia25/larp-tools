{-# LANGUAGE TypeFamilies #-}

{- | The local files a command reads, hashes, moves or removes. Commands
reach the disk only through this effect, so tests run them on an
in-memory file system.
-}
module LarpTools.Files
    ( Files (..)
    , hashFile
    , fileSize
    , pathExists
    , moveFile
    , removeFile
    , FileFailure (..)
    , describeFileFailure
    , runFilesIO
    ) where

import Control.Exception (IOException, try)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import Numeric.Natural (Natural)
import System.Directory (doesPathExist, getFileSize, renameFile)
import System.IO (IOMode (ReadMode), withBinaryFile)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import System.Directory qualified as Directory

import LarpTools.Release.Sha256 (Sha256, feedHashing, finishHashing, startHashing)


-- | The file operations.
data Files :: Effect where
    HashFile :: FilePath -> Files m (Either FileFailure Sha256)
    FileSize :: FilePath -> Files m (Either FileFailure Natural)
    PathExists :: FilePath -> Files m Bool
    MoveFile :: FilePath -> FilePath -> Files m (Either FileFailure ())
    RemoveFile :: FilePath -> Files m ()


type instance DispatchOf Files = Dynamic


-- | The SHA-256 of a file's bytes.
hashFile :: (Files :> es) => FilePath -> Eff es (Either FileFailure Sha256)
hashFile = send . HashFile


-- | A file's size in bytes.
fileSize :: (Files :> es) => FilePath -> Eff es (Either FileFailure Natural)
fileSize = send . FileSize


-- | Whether anything (a file, a folder, a link) is at the path.
pathExists :: (Files :> es) => FilePath -> Eff es Bool
pathExists = send . PathExists


-- | Rename a file within its file system. Callers check that nothing is at
-- the destination first: a rename replaces what is there.
moveFile :: (Files :> es) => FilePath -> FilePath -> Eff es (Either FileFailure ())
moveFile from to = send $ MoveFile from to


-- | Remove a file the command made, if it is there; never a folder. A
-- failure is ignored (cleaning up must not hide the error that led to it).
removeFile :: (Files :> es) => FilePath -> Eff es ()
removeFile = send . RemoveFile


-- | A file operation that failed: the path and why.
data FileFailure = FileFailure FilePath Text
    deriving stock (Eq, Show)


-- | One line for a person.
describeFileFailure :: FileFailure -> Text
describeFileFailure (FileFailure path why) = T.pack path <> ": " <> why


-- | The real disk.
runFilesIO :: (IOE :> es) => Eff (Files : es) a -> Eff es a
runFilesIO = interpret_ $ \case
    HashFile path -> liftIO $ caught path $ withBinaryFile path ReadMode $ \handle ->
        let go hashing = do
                chunk <- BS.hGetSome handle 1_048_576
                if BS.null chunk then pure $ finishHashing hashing else go $ feedHashing hashing chunk
         in go startHashing
    FileSize path -> liftIO $ caught path $ fromInteger <$> getFileSize path
    PathExists path -> liftIO $ doesPathExist path
    MoveFile from to -> liftIO $ caught from $ renameFile from to
    RemoveFile path -> liftIO $ do
        _ <- try @IOException $ Directory.removeFile path
        pure ()
  where
    caught path action = either (\(e :: IOException) -> Left $ FileFailure path $ T.pack $ show e) Right <$> try action
