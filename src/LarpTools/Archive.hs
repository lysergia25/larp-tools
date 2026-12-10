{-# LANGUAGE TypeFamilies #-}

{- | Zip files, through Info-ZIP's @zip@ and @unzip@: list a zip, read
one entry, unpack one, and make one from a staged folder with every entry
dated alike (so the same inputs give the same zip). What goes in a zip is
decided elsewhere ("LarpTools.Publish.Package"); this effect only carries
it out.
-}
module LarpTools.Archive
    ( Archive (..)
    , ArchiveFailure (..)
    , describeArchiveFailure
    , listEntries
    , readEntry
    , unpack
    , makeZip
    , runArchiveProcess
    ) where

import Control.Exception (IOException, try)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import System.Directory (doesDirectoryExist, listDirectory, setModificationTime)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.Process.Typed (nullStream, proc, readProcess, setStdin, setWorkingDir)

import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.IOProblem (describeIOProblem, ioProblem)


-- | The zip operations.
data Archive :: Effect where
    ListEntries :: FilePath -> Archive m (Either ArchiveFailure [Text])
    ReadEntry :: FilePath -> Text -> Archive m (Either ArchiveFailure ByteString)
    Unpack :: FilePath -> FilePath -> Archive m (Either ArchiveFailure ())
    MakeZip :: FilePath -> [Text] -> Integer -> FilePath -> Archive m (Either ArchiveFailure ())


type instance DispatchOf Archive = Dynamic


-- | Why a zip operation failed: the zip and what the program said.
data ArchiveFailure = ArchiveFailure FilePath Text
    deriving stock (Eq, Show)


-- | One line for a person.
describeArchiveFailure :: ArchiveFailure -> Text
describeArchiveFailure (ArchiveFailure path why) = T.pack path <> ": " <> why


-- | A zip's entry names, folders (ending in @/@) included, in its order.
listEntries :: (Archive :> es) => FilePath -> Eff es (Either ArchiveFailure [Text])
listEntries = send . ListEntries


-- | One entry's bytes; a missing entry is a failure.
readEntry :: (Archive :> es) => FilePath -> Text -> Eff es (Either ArchiveFailure ByteString)
readEntry zip' entry = send $ ReadEntry zip' entry


-- | Unpack a zip into a folder.
unpack :: (Archive :> es) => FilePath -> FilePath -> Eff es (Either ArchiveFailure ())
unpack zip' dir = send $ Unpack zip' dir


-- | Make a zip of the named top-level entries of a staged folder, every
-- file and folder there dated at the given time (seconds since the
-- epoch), without extra attributes (@zip -X@).
makeZip :: (Archive :> es) => FilePath -> [Text] -> Integer -> FilePath -> Eff es (Either ArchiveFailure ())
makeZip stage roots time out = send $ MakeZip stage roots time out


-- | Run @zip@ and @unzip@.
runArchiveProcess :: (IOE :> es) => Eff (Archive : es) a -> Eff es a
runArchiveProcess = interpret_ $ \case
    ListEntries zip' -> liftIO $ fmap (filter (not . T.null) . T.lines . text) <$> run zip' Nothing "unzip" ["-Z1", zip']
    ReadEntry zip' entry -> liftIO $ fmap LBS.toStrict <$> run zip' Nothing "unzip" ["-p", zip', T.unpack entry]
    Unpack zip' dir -> liftIO $ void <$> run zip' Nothing "unzip" ["-q", "-o", zip', "-d", dir]
    MakeZip stage roots time out -> liftIO $ do
        dated <- try @IOException $ dateTree stage (posixSecondsToUTCTime $ fromInteger time)
        case dated of
            Left e -> pure $ Left $ ArchiveFailure stage $ describeIOProblem (ioProblem e)
            Right () -> void <$> run out (Just stage) "zip" (["-X", "-r", "-q", out] <> map T.unpack roots)
  where
    run path dir program args = do
        result <- try @IOException $ readProcess $ setStdin nullStream $ maybe id setWorkingDir dir $ proc program args
        pure $ case result of
            Left e -> Left $ ArchiveFailure path $ T.pack program <> " could not be started: " <> describeIOProblem (ioProblem e)
            Right (ExitSuccess, out, _) -> Right out
            Right (ExitFailure code, _, err) -> Left $ ArchiveFailure path $ T.pack program <> " exited " <> T.pack (show code) <> ": " <> lastLine err
    lastLine out = case reverse $ filter (not . T.null) $ T.lines $ text out of
        line : _ -> line
        [] -> "(no message)"
    -- Every entry under the folder, files first, then the folder itself.
    dateTree dir t = do
        names <- listDirectory dir
        mapM_
            ( \name -> do
                let path = dir </> name
                isDir <- doesDirectoryExist path
                if isDir then dateTree path t else setModificationTime path t
            )
            names
        setModificationTime dir t


text :: LBS.ByteString -> Text
text = TE.decodeUtf8With TE.lenientDecode . LBS.toStrict
