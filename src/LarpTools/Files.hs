{-# LANGUAGE TypeFamilies #-}

{- | The local files a command reads, writes, hashes, copies, moves or
removes. Commands reach the disk only through this effect, so tests run
them on an in-memory file system.
-}
module LarpTools.Files
    ( Files (..)
    , hashFile
    , fileSize
    , pathExists
    , moveFile
    , removeFile
    , readBytes
    , foldLines
    , writeBytes
    , copyFileTo
    , listFiles
    , makeDirectory
    , removeTree
    , FileFailure (..)
    , describeFileFailure
    , runFilesIO
    ) where

import Control.Exception (IOException, try)
import Data.Bits (complement, shiftR, (.&.), (.|.))
import Data.ByteString (ByteString)
import Data.List (sort)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import Numeric.Natural (Natural)
import System.Directory (doesPathExist, getFileSize, renameFile)
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (ReadMode), hIsEOF, withBinaryFile)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import System.Directory qualified as Directory
import System.Posix.Files qualified as Posix

import LarpTools.IOProblem (IOProblem, describeIOProblem, ioProblem)
import LarpTools.Release.Sha256 (Sha256, feedHashing, finishHashing, startHashing)


-- | The file operations.
data Files :: Effect where
    HashFile :: FilePath -> Files m (Either FileFailure Sha256)
    FileSize :: FilePath -> Files m (Either FileFailure Natural)
    PathExists :: FilePath -> Files m Bool
    MoveFile :: FilePath -> FilePath -> Files m (Either FileFailure ())
    RemoveFile :: FilePath -> Files m ()
    ReadBytes :: FilePath -> Files m (Either FileFailure ByteString)
    FoldLines :: FilePath -> (s -> ByteString -> s) -> s -> Files m (Either FileFailure s)
    WriteBytes :: FilePath -> ByteString -> Bool -> Files m (Either FileFailure ())
    CopyFileTo :: FilePath -> FilePath -> Files m (Either FileFailure ())
    ListFiles :: FilePath -> Files m (Either FileFailure [FilePath])
    MakeDirectory :: FilePath -> Files m (Either FileFailure ())
    RemoveTree :: FilePath -> Files m ()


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


-- | A file's bytes.
readBytes :: (Files :> es) => FilePath -> Eff es (Either FileFailure ByteString)
readBytes = send . ReadBytes


-- | Fold a file's lines (bytes, without the newline), first to last,
-- holding one line at a time: for files too big to read whole. Each step
-- is evaluated before the next line is read.
foldLines :: (Files :> es) => FilePath -> (s -> ByteString -> s) -> s -> Eff es (Either FileFailure s)
foldLines path step start = send $ FoldLines path step start


-- | Write a file (its folders made as needed), executable or not; what
-- was there is replaced.
writeBytes :: (Files :> es) => FilePath -> ByteString -> Bool -> Eff es (Either FileFailure ())
writeBytes path bytes executable = send $ WriteBytes path bytes executable


-- | Copy a file with its permissions (the target's folders made as
-- needed); what was there is replaced.
copyFileTo :: (Files :> es) => FilePath -> FilePath -> Eff es (Either FileFailure ())
copyFileTo from to = send $ CopyFileTo from to


-- | Every file under a folder, as paths relative to it, sorted.
listFiles :: (Files :> es) => FilePath -> Eff es (Either FileFailure [FilePath])
listFiles = send . ListFiles


-- | Make a folder and its parents, if they are not there.
makeDirectory :: (Files :> es) => FilePath -> Eff es (Either FileFailure ())
makeDirectory = send . MakeDirectory


-- | Remove a folder the command made, with what is in it, if it is
-- there. Like 'removeFile', a failure is ignored.
removeTree :: (Files :> es) => FilePath -> Eff es ()
removeTree = send . RemoveTree


-- | A file operation that failed: the path and why.
data FileFailure = FileFailure FilePath IOProblem
    deriving stock (Eq, Show)


-- | One line for a person.
describeFileFailure :: FileFailure -> Text
describeFileFailure (FileFailure path problem) = T.pack path <> ": " <> describeIOProblem problem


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
    ReadBytes path -> liftIO $ caught path $ BS.readFile path
    FoldLines path step start -> liftIO $ caught path $ withBinaryFile path ReadMode $ \handle ->
        let go !acc = do
                done <- hIsEOF handle
                if done then pure acc else BC.hGetLine handle >>= go . step acc
         in go start
    WriteBytes path bytes executable -> liftIO $ caught path $ do
        Directory.createDirectoryIfMissing True $ takeDirectory path
        BS.writeFile path bytes
        -- Executable for whoever may read it (as git checks out a 755
        -- file); otherwise as the umask left it.
        mode <- Posix.fileMode <$> Posix.getFileStatus path
        let readable = mode .&. 0o444
        Posix.setFileMode path $ if executable then mode .|. (readable `shiftR` 2) else mode .&. complement 0o111
    CopyFileTo from to -> liftIO $ caught from $ do
        Directory.createDirectoryIfMissing True $ takeDirectory to
        Directory.copyFileWithMetadata from to
    ListFiles dir -> liftIO $ caught dir $ sort <$> walk ""
      where
        walk rel = do
            names <- Directory.listDirectory (dir </> rel)
            concat
                <$> mapM
                    ( \name -> do
                        let path = if null rel then name else rel </> name
                        isDir <- Directory.doesDirectoryExist (dir </> path)
                        if isDir then walk path else pure [path]
                    )
                    names
    MakeDirectory dir -> liftIO $ caught dir $ Directory.createDirectoryIfMissing True dir
    RemoveTree dir -> liftIO $ do
        _ <- try @IOException $ Directory.removePathForcibly dir
        pure ()
  where
    caught path action = either (\(e :: IOException) -> Left $ FileFailure path $ ioProblem e) Right <$> try action
