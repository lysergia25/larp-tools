{-# LANGUAGE TypeFamilies #-}

{- | What @mutate@ does to the world: read the original's files, take a
snapshot of it, make copies, write a mutant's edit into a copy, run a
step there under a time limit, remove a copy, and say how it goes.

The real interpreter never writes to the original folder's files. For a
git repository it commits the working tree, every file but the ignored
ones, through an index of its own (objects and a commit no ref names; the
repository's index stays as it is), and makes each copy a worktree of
that commit, so a copy holds what the folder holds now, committed,
staged, new or not; a copy is removed through git, so its record goes
too. A folder that is not in a
git repository is copied whole. Copies and logs live in the run's own
folder; each step runs in a process group of its own, which is killed at
the time limit and when the step ends, so nothing it started lives on.
-}
module LarpTools.Mutate.Work
    ( -- * The effect
      Work (..)
    , Source (..)
    , SourceKind (..)
    , Copy (..)
    , SnapshotFailure (..)
    , readOriginal
    , takeSnapshot
    , makeCopy
    , writeCopyFile
    , runStep
    , removeCopy
    , note

      -- * The real interpreter
    , runWorkIO
    ) where

import Control.Concurrent.STM (TMVar, atomically, newTMVarIO, putTMVar, takeTMVar)
import Control.Exception (IOException, SomeException, bracket, bracket_, displayException, try)
import Control.Monad (void)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT)
import Data.ByteString (ByteString)
import Data.Foldable (for_)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import GHC.Clock (getMonotonicTime)
import Numeric.Natural (Natural)
import System.Directory
    ( copyFileWithMetadata
    , createDirectory
    , createDirectoryIfMissing
    , doesDirectoryExist
    , doesFileExist
    , removePathForcibly
    )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (IOMode (..), SeekMode (AbsoluteSeek), hClose, hFileSize, hSeek, openBinaryFile, withBinaryFile)
import System.Posix.Signals (sigKILL, sigTERM, signalProcessGroup)
import System.Process.Typed
    ( getPid
    , nullStream
    , proc
    , readProcess
    , setCreateGroup
    , setEnv
    , setStderr
    , setStdin
    , setStdout
    , setWorkingDir
    , startProcess
    , stopProcess
    , useHandleOpen
    , waitExitCode
    )
import System.Timeout (timeout)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Cpu (Placement, placeCommand)
import LarpTools.IOProblem (describeIOProblem, ioProblem)
import LarpTools.Mutate.Plan (Argv (..), SourcePath, sourcePath)
import LarpTools.Mutate.Verdict (Step (..), StepExit (..), StepKind (..), StepResult (..))


-- | The folder as it was when the run began.
data Source = Source
    { original :: FilePath
    -- ^ The folder the plan names (absolute).
    , sourceKind :: SourceKind
    }
    deriving stock (Eq, Show)


data SourceKind
    = -- | In a git repository: its top, the folder's place in it, and
      -- the snapshot's commit.
      GitSource {top :: FilePath, inside :: FilePath, commit :: Text}
    | -- | Not in one: copied whole.
      FolderSource
    deriving stock (Eq, Show)


-- | A copy: its name, its top, the folder in it that matches the
-- original (where steps run and edits go), and for a worktree the
-- repository it belongs to.
data Copy = Copy
    { name :: String
    , root :: FilePath
    , folder :: FilePath
    , worktreeOf :: Maybe FilePath
    }
    deriving stock (Eq, Show)


-- | Why there is no snapshot.
data SnapshotFailure
    = -- | The folder is not there.
      NoSuchFolder
    | -- | git refused: why.
      SnapshotRefused Text
    deriving stock (Eq, Show)


-- | The world, as @mutate@ needs it.
data Work :: Effect where
    ReadOriginal :: FilePath -> SourcePath -> Work m (Either Text (Maybe ByteString))
    TakeSnapshot :: FilePath -> Work m (Either SnapshotFailure Source)
    MakeCopy :: Source -> String -> Work m (Either Text Copy)
    WriteCopyFile :: Copy -> SourcePath -> ByteString -> ByteString -> Work m (Either Text ())
    RunStep :: Copy -> Placement -> [(String, String)] -> Natural -> Step -> Maybe Double -> Work m StepResult
    RemoveCopy :: Copy -> Work m (Either Text ())
    Note :: Text -> Work m ()


type instance DispatchOf Work = Dynamic


-- | A file of the original folder: its bytes, 'Nothing' when there is no
-- such file, or why it could not be read.
readOriginal :: (Work :> es) => FilePath -> SourcePath -> Eff es (Either Text (Maybe ByteString))
readOriginal folder path = send $ ReadOriginal folder path


-- | The folder as it is now, for copies to be made from.
takeSnapshot :: (Work :> es) => FilePath -> Eff es (Either SnapshotFailure Source)
takeSnapshot = send . TakeSnapshot


-- | A copy of the snapshot, by this name (unique in the run).
makeCopy :: (Work :> es) => Source -> String -> Eff es (Either Text Copy)
makeCopy source name = send $ MakeCopy source name


-- | Replace a copy's file, which must hold the first bytes, with the
-- second.
writeCopyFile :: (Work :> es) => Copy -> SourcePath -> ByteString -> ByteString -> Eff es (Either Text ())
writeCopyFile copy path old new = send $ WriteCopyFile copy path old new


-- | Run a step in a copy, placed, with these variables added to the
-- environment; the number orders its log among the copy's; the limit in
-- seconds.
runStep :: (Work :> es) => Copy -> Placement -> [(String, String)] -> Natural -> Step -> Maybe Double -> Eff es StepResult
runStep copy placement env index step limit = send $ RunStep copy placement env index step limit


removeCopy :: (Work :> es) => Copy -> Eff es (Either Text ())
removeCopy = send . RemoveCopy


-- | A progress line for whoever watches.
note :: (Work :> es) => Text -> Eff es ()
note = send . Note


-- | The real world: copies under @<work>/copies@, logs under
-- @<work>/logs@, progress lines to the action given (stderr, for the
-- command).
runWorkIO :: (IOE :> es) => FilePath -> (Text -> IO ()) -> Eff (Work : es) a -> Eff es a
runWorkIO work say action = do
    gitLock <- liftIO $ newTMVarIO ()
    interpret_ (handle gitLock) action
  where
    handle :: (IOE :> es) => TMVar () -> Work (Eff localEs) b -> Eff es b
    handle gitLock = \case
        ReadOriginal folder path -> liftIO $ readOriginalIO folder path
        TakeSnapshot folder -> liftIO $ either (Left . SnapshotRefused) id <$> guarded (Right <$> snapshotIO work folder)
        MakeCopy source name -> liftIO $ guarded $ copyIO gitLock work source name
        WriteCopyFile copy path old new -> liftIO $ guarded $ writeIO copy path old new
        RunStep copy placement env index step limit -> liftIO $ stepIO work copy placement env index step limit
        RemoveCopy copy -> liftIO $ guarded $ removeIO gitLock copy
        Note line -> liftIO $ say line


-- | An exception (the disk, a program missing) as a failure.
guarded :: IO (Either Text a) -> IO (Either Text a)
guarded act = either (\(e :: SomeException) -> Left $ T.pack $ displayException e) id <$> try act


readOriginalIO :: FilePath -> SourcePath -> IO (Either Text (Maybe ByteString))
readOriginalIO folder path = do
    let file = folder </> sourcePath path
    exists <- doesFileExist file
    if not exists
        then pure $ Right Nothing
        else either (\(e :: IOException) -> Left $ T.pack file <> ": " <> describeIOProblem (ioProblem e)) (Right . Just) <$> try (BS.readFile file)


-- | @git -C DIR ARGS@: its output, or why not.
git :: FilePath -> [String] -> IO (Either Text ByteString)
git = gitWith []


-- | 'git' with these variables added to the environment.
gitWith :: [(String, String)] -> FilePath -> [String] -> IO (Either Text ByteString)
gitWith extra dir args = do
    env <- if null extra then pure Nothing else Just . (extra <>) . filter ((`notElem` map fst extra) . fst) <$> getEnvironment
    let config = setStdin nullStream $ maybe id setEnv env $ proc "git" (["-C", dir] <> args)
    try (readProcess config) >>= \case
        Left (e :: IOException) -> pure $ Left $ "git could not be started: " <> describeIOProblem (ioProblem e)
        Right (ExitSuccess, out, _) -> pure $ Right $ LBS.toStrict out
        Right (ExitFailure code, _, err) ->
            pure $ Left $ "git " <> T.unwords (map T.pack args) <> " exited " <> T.pack (show code) <> ": " <> T.strip (lenient $ LBS.toStrict err)


lenient :: ByteString -> Text
lenient = TE.decodeUtf8With TE.lenientDecode


-- | The folder as it is: outside git, itself; in a repository, a commit
-- of its working tree, made through an index of the run's own (a copy of
-- the repository's, for its file times), so the repository's index,
-- refs and files stay as they are.
snapshotIO :: FilePath -> FilePath -> IO (Either SnapshotFailure Source)
snapshotIO work folder = do
    exists <- doesDirectoryExist folder
    if not exists
        then pure $ Left NoSuchFolder
        else
            git folder ["rev-parse", "--show-toplevel"] >>= \case
                -- not in a repository (or no git): a plain copy
                Left _ -> pure $ Right Source {original = folder, sourceKind = FolderSource}
                Right topOut -> do
                    let top = BC.unpack $ BC.strip topOut
                    either (Left . SnapshotRefused) (\(inside, commit) -> Right Source {original = folder, sourceKind = GitSource {top, inside, commit}})
                        <$> commitWorkingTree work folder top


-- | The working tree, every file but the ignored ones, as a commit whose
-- parent is @HEAD@ (when there is one); and the folder's place in it.
commitWorkingTree :: FilePath -> FilePath -> FilePath -> IO (Either Text (FilePath, Text))
commitWorkingTree work folder top = runExceptT $ do
    prefix <- ExceptT $ git folder ["rev-parse", "--show-prefix"]
    realIndex <- BC.unpack . BC.strip <$> ExceptT (git top ["rev-parse", "--path-format=absolute", "--git-path", "index"])
    let index = work </> "snapshot.index"
        withIndex = ExceptT . gitWith [("GIT_INDEX_FILE", index)] top
        -- the commit is never shown: a fixed identity lets it be made
        -- where git has none configured
        named = ["-c", "user.name=larp-tools mutate", "-c", "user.email=mutate@larp-tools.invalid"]
    headCommit <- liftIO $ either (const Nothing) (Just . BC.unpack . BC.strip) <$> git top ["rev-parse", "--verify", "--quiet", "HEAD"]
    hasIndex <- liftIO $ doesFileExist realIndex
    liftIO $ createDirectoryIfMissing True work
    if hasIndex
        then liftIO $ copyFileWithMetadata realIndex index
        else void $ withIndex $ "read-tree" : maybe ["--empty"] pure headCommit
    _ <- withIndex ["add", "--all", "--", "."]
    tree <- withIndex ["write-tree"]
    commit <-
        ExceptT $
            git top $
                named <> ["commit-tree", BC.unpack (BC.strip tree), "-m", "larp-tools mutate: the working tree"] <> maybe [] (\h -> ["-p", h]) headCommit
    liftIO $ removePathForcibly index
    pure (BC.unpack $ BC.dropWhileEnd (== '/') $ BC.strip prefix, T.strip $ lenient commit)


copyIO :: TMVar () -> FilePath -> Source -> String -> IO (Either Text Copy)
copyIO gitLock work source name = do
    let root = work </> "copies" </> name
    createDirectoryIfMissing True $ takeDirectory root
    case source.sourceKind of
        FolderSource -> do
            createDirectory root
            (code, _, err) <- readProcess $ setStdin nullStream $ proc "cp" ["-a", source.original <> "/.", root]
            pure $ case code of
                ExitSuccess -> Right Copy {name, root, folder = root, worktreeOf = Nothing}
                ExitFailure _ -> Left $ "cp could not copy " <> T.pack source.original <> ": " <> T.strip (lenient $ LBS.toStrict err)
        GitSource {top, inside, commit} -> do
            added <-
                withLock gitLock $
                    git top ["-c", "core.hooksPath=/dev/null", "worktree", "add", "--detach", "--quiet", root, T.unpack commit]
            pure $ case added of
                Left why -> Left why
                Right _ -> Right Copy {name, root, folder = if null inside then root else root </> inside, worktreeOf = Just top}


writeIO :: Copy -> SourcePath -> ByteString -> ByteString -> IO (Either Text ())
writeIO copy path old new = do
    let file = copy.folder </> sourcePath path
        shown = T.pack $ sourcePath path
    exists <- doesFileExist file
    if not exists
        then pure $ Left $ "the copy has no " <> shown <> ": a copy holds every file but the ignored ones"
        else do
            now <- BS.readFile file
            if now /= old
                then pure $ Left $ "the copy's " <> shown <> " differs from the original's: was it changed during the run?"
                else Right () <$ BS.writeFile file new


-- | A step: its output to its own log, its process group killed at the
-- limit (TERM, five seconds, KILL) and again when it ends.
stepIO :: FilePath -> Copy -> Placement -> [(String, String)] -> Natural -> Step -> Maybe Double -> IO StepResult
stepIO work copy placement extra index step limit = do
    let logDir = work </> "logs"
        logFile = logDir </> (copy.name <> "-" <> show index <> "-" <> slug step.kind <> ".log")
        (program, args) = placeCommand placement (T.unpack step.argv.program) (map T.unpack step.argv.args)
    createDirectoryIfMissing True logDir
    inherited <- getEnvironment
    let env = Map.toList $ Map.fromList extra `Map.union` Map.fromList inherited
    start <- getMonotonicTime
    exit <- withBinaryFile logFile WriteMode $ \h -> do
        let config =
                setCreateGroup True $
                    setStdin nullStream $
                        setStdout (useHandleOpen h) $
                            setStderr (useHandleOpen h) $
                                setWorkingDir copy.folder $
                                    setEnv env $
                                        proc program args
        try (bracket (startProcess config) stopGroup waitLimited) >>= \case
            Left (e :: IOException) -> pure $ CouldNotStart $ T.pack program <> " could not be started: " <> describeIOProblem (ioProblem e)
            Right e -> pure e
    end <- getMonotonicTime
    outputTail <- tailOf logFile
    pure StepResult {exit, seconds = end - start, outputTail, logFile}
  where
    micro s = max 1 $ round (s * 1000000)
    waitLimited p = do
        group <- getPid p
        case limit of
            Nothing -> exited <$> waitExitCode p
            Just s ->
                timeout (micro s) (waitExitCode p) >>= \case
                    Just code -> pure $ exited code
                    Nothing -> do
                        for_ group $ signalGroup sigTERM
                        void $ timeout 5000000 $ waitExitCode p
                        for_ group $ signalGroup sigKILL
                        void $ waitExitCode p
                        pure TimedOut
    stopGroup p = do
        group <- getPid p
        for_ group $ signalGroup sigKILL
        stopProcess p
    signalGroup sig pid = void (try (signalProcessGroup sig pid) :: IO (Either IOException ()))
    exited = \case
        ExitSuccess -> Exited 0
        ExitFailure code -> Exited code
    slug = \case
        SetupStep -> "setup"
        BuildStep -> "build"
        TestStep -> "test"
        NamedTestStep _ -> "test-one"


-- | The last lines of a log that say something (from its last 64 KiB).
tailOf :: FilePath -> IO [Text]
tailOf file =
    try readEnd >>= \case
        Left (_ :: IOException) -> pure []
        Right bytes -> pure $ reverse $ take 12 $ reverse $ filter (not . T.null . T.strip) $ T.lines $ lenient bytes
  where
    readEnd = do
        h <- openBinaryFile file ReadMode
        size <- hFileSize h
        let from = max 0 (size - 65536)
        hSeek h AbsoluteSeek from
        bytes <- BS.hGetContents h
        hClose h
        pure $ if from > 0 then BC.drop 1 (BC.dropWhile (/= '\n') bytes) else bytes


removeIO :: TMVar () -> Copy -> IO (Either Text ())
removeIO gitLock copy = do
    removed <- case copy.worktreeOf of
        Nothing -> pure $ Right ()
        Just top -> withLock gitLock $ void <$> git top ["worktree", "remove", "--force", "--force", copy.root]
    removePathForcibly copy.root
    pure removed


-- | Run the action holding the lock, one holder at a time; the lock is
-- put back when the action returns or throws.
withLock :: TMVar () -> IO a -> IO a
withLock lock = bracket_ (atomically $ takeTMVar lock) (atomically $ putTMVar lock ())
