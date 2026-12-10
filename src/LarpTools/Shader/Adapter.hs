{-# LANGUAGE TypeFamilies #-}

{- | The @shader-info@ adapter (@rust/adapters/shader-info@): a revision
named, its adapter built against that revision's crates (or taken from
the cache), and run. The adapter's sources are installed with the tool
('adapterFiles'); a build copies them into @.larp-tools/@ of a worktree of
the revision, with the revision's own @Cargo.lock@, and builds offline, so
it needs nothing but the cargo registry larp itself builds from.

A build lives in a folder of its own that the run makes and removes (the
worktree is removed through git); only the built program and the
revision's replacement-shader names are kept, in the cache entry named by
the commit and the adapter's sources. Nothing here writes to the larp
checkout but git's own worktree records, which the run removes again.
-}
module LarpTools.Shader.Adapter
    ( ShaderAdapter (..)
    , resolveRevision
    , prepareAdapter
    , runAdapter
    , Prepared (..)
    , AdapterFailure (..)
    , describeAdapterFailure
    , AdapterSetup (..)
    , runShaderAdapterIO
    , adapterFiles
    , sourcesKey
    , adapterEnvironment
    , cacheEntryName
    ) where

import Control.Exception (IOException, SomeException, displayException, finally, try)
import Control.Monad (forM, forM_)
import Data.ByteString (ByteString)
import Data.List (isPrefixOf)
import Data.Text (Text)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import System.Directory
    ( copyFile
    , createDirectory
    , createDirectoryIfMissing
    , doesFileExist
    , removeDirectoryRecursive
    , renameFile
    )
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.Posix.Process (getProcessID)
import System.Process.Typed (nullStream, proc, readProcess, setEnv, setStdin, setWorkingDir)

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Cpu (Placement (..), placeCommand)
import LarpTools.Forge.Types (Sha, mkSha, renderSha)
import LarpTools.IOProblem (describeIOProblem, ioProblem)
import LarpTools.Release.Sha256 (renderSha256, sha256Strict)


-- | What the command asks of the adapter.
data ShaderAdapter :: Effect where
    ResolveRevision :: Text -> ShaderAdapter m (Either AdapterFailure Sha)
    PrepareAdapter :: Sha -> Placement -> ShaderAdapter m (Either AdapterFailure Prepared)
    RunAdapter :: Prepared -> Placement -> [String] -> ShaderAdapter m (Either AdapterFailure [ByteString])


type instance DispatchOf ShaderAdapter = Dynamic


-- | The commit a revision (a branch, a tag, a commit, @HEAD@) names in the
-- larp checkout.
resolveRevision :: (ShaderAdapter :> es) => Text -> Eff es (Either AdapterFailure Sha)
resolveRevision = send . ResolveRevision


-- | The adapter of a commit: from the cache, or built (where the placement
-- says).
prepareAdapter :: (ShaderAdapter :> es) => Sha -> Placement -> Eff es (Either AdapterFailure Prepared)
prepareAdapter commit placement = send $ PrepareAdapter commit placement


-- | Run a prepared adapter with these arguments (where the placement
-- says); its output lines.
runAdapter :: (ShaderAdapter :> es) => Prepared -> Placement -> [String] -> Eff es (Either AdapterFailure [ByteString])
runAdapter prepared placement args = send $ RunAdapter prepared placement args


-- | A commit's adapter, ready to run.
data Prepared = Prepared
    { commit :: Sha
    , executable :: FilePath
    , replacements :: FilePath
    -- ^ The revision's @shaders/replace@ file names, one per line.
    , built :: Bool
    -- ^ Built by this run (or taken from the cache).
    }
    deriving stock (Eq, Show)


-- | Why the adapter gave no answer.
data AdapterFailure
    = -- | git would not name the revision, or failed in the checkout: why.
      GitRefused Text
    | -- | The adapter did not build: the end of cargo's output.
      BuildFailed Text
    | -- | The adapter exited with this code: the end of what it wrote to
      -- stderr.
      AdapterExited Int Text
    | -- | A program could not be started, or the disk refused: why.
      CannotRun Text
    deriving stock (Eq, Show)


describeAdapterFailure :: AdapterFailure -> Text
describeAdapterFailure = \case
    GitRefused why -> "git: " <> why
    BuildFailed tailText -> "the adapter did not build:\n" <> tailText
    AdapterExited code tailText -> "the adapter exited " <> T.pack (show code) <> ":\n" <> tailText
    CannotRun why -> why


-- | Where the real interpreter works.
data AdapterSetup = AdapterSetup
    { checkout :: FilePath
    -- ^ The larp checkout revisions are named in.
    , cacheDir :: FilePath
    -- ^ Built adapters, by commit and sources (@<cache>/shader-info/@).
    , installed :: FilePath -> IO FilePath
    -- ^ Where an installed adapter file is (@getDataFileName@).
    }


-- | The adapter's files, as installed (paths in this repository) and as
-- a worktree's @.larp-tools/@ holds them. @src/main.rs@ and @build.rs@
-- take the shared modules by @include!@ from these places.
adapterFiles :: [(FilePath, FilePath)]
adapterFiles =
    [ ("rust/adapters/shader-info/Cargo.toml", "shader-info/Cargo.toml")
    , ("rust/adapters/shader-info/build.rs", "shader-info/build.rs")
    , ("rust/adapters/shader-info/src/main.rs", "shader-info/src/main.rs")
    , ("rust/ab-protocol/src/json.rs", "ab-protocol/src/json.rs")
    , ("rust/ab-protocol/src/info.rs", "ab-protocol/src/info.rs")
    , ("rust/shader-info-core/src/loops.rs", "shader-info-core/src/loops.rs")
    , ("rust/shader-info-core/src/settings.rs", "shader-info-core/src/settings.rs")
    , ("rust/shader-info-core/src/sha256.rs", "shader-info-core/src/sha256.rs")
    , ("rust/shader-info-core/src/sources.rs", "shader-info-core/src/sources.rs")
    ]


-- | What a built adapter is kept by, besides its commit: the SHA-256 of
-- its files' places and bytes, in 'adapterFiles' order.
sourcesKey :: [(FilePath, ByteString)] -> Text
sourcesKey files = renderSha256 $ sha256Strict $ BS.concat [BC.pack (place <> "\n") <> len bytes <> bytes | (place, bytes) <- files]
  where
    len bytes = BC.pack (show (BS.length bytes) <> "\n")


-- | The cache entry's folder name: the commit's and the key's first 12
-- digits.
cacheEntryName :: Sha -> Text -> FilePath
cacheEntryName commit key = T.unpack $ T.take 12 (renderSha commit) <> "-" <> T.take 12 key


-- | The environment the adapter runs in: this one without the variables
-- larp reads to change a translation (@LARP_*@) or that older A/B scripts
-- set (@XAB_*@); the adapter sets the settings it is asked for itself.
adapterEnvironment :: [(String, String)] -> [(String, String)]
adapterEnvironment = filter (\(k, _) -> not ("LARP_" `isPrefixOf` k || "XAB_" `isPrefixOf` k))


-- | The real adapter: git in the checkout, cargo in a worktree, the
-- program itself.
runShaderAdapterIO :: (IOE :> es) => AdapterSetup -> Eff (ShaderAdapter : es) a -> Eff es a
runShaderAdapterIO setup = interpret_ $ \case
    ResolveRevision rev -> liftIO $ resolve setup rev
    PrepareAdapter commit placement -> liftIO $ guarded $ prepare setup commit placement
    RunAdapter prepared placement args -> liftIO $ guarded $ runIt prepared placement args


-- | An exception (the disk, a program missing) as a failure.
guarded :: IO (Either AdapterFailure a) -> IO (Either AdapterFailure a)
guarded act = either (\(e :: SomeException) -> Left $ CannotRun $ T.pack $ displayException e) id <$> try act


resolve :: AdapterSetup -> Text -> IO (Either AdapterFailure Sha)
resolve setup rev = do
    out <- git setup ["rev-parse", "--verify", "--quiet", "--end-of-options", T.unpack rev <> "^{commit}"]
    pure $ case out of
        Left failure -> Left failure
        Right said -> either (const $ Left $ GitRefused $ "not a commit: " <> said) Right $ mkSha $ T.strip said


-- | @git -C <checkout> ARGS@: its output, or why not.
git :: AdapterSetup -> [String] -> IO (Either AdapterFailure Text)
git setup args =
    try (readProcess $ setStdin nullStream $ proc "git" (["-C", setup.checkout] <> args)) >>= \case
        Left (e :: IOException) -> pure $ Left $ CannotRun $ "git could not be started: " <> describeIOProblem (ioProblem e)
        Right (ExitSuccess, out, _) -> pure $ Right $ text out
        Right (ExitFailure code, _, err) -> pure $ Left $ GitRefused $ "exit " <> T.pack (show code) <> " for git " <> T.unwords (map T.pack args) <> ": " <> lastLines 3 err


prepare :: AdapterSetup -> Sha -> Placement -> IO (Either AdapterFailure Prepared)
prepare setup commit placement = do
    sources <- forM adapterFiles $ \(from, to) -> (to,) <$> (setup.installed from >>= BS.readFile)
    let entry = setup.cacheDir </> "shader-info" </> cacheEntryName commit (sourcesKey sources)
        executable = entry </> "shader-info"
        replacements = entry </> "replacements.txt"
        ready = Prepared {commit, executable, replacements, built = False}
    cached <- (&&) <$> doesFileExist executable <*> doesFileExist replacements
    if cached
        then pure $ Right ready
        else do
            pid <- getProcessID
            let folder = setup.cacheDir </> "shader-info" </> ("build-" <> T.unpack (T.take 12 $ renderSha commit) <> "-" <> show pid)
            createDirectoryIfMissing True $ takeDirectory folder
            -- the run's own folder: refused if it is there already
            createDirectory folder
            (build folder sources >>= traverse (keep ready)) `finally` cleanUp folder
  where
    -- the program and the names into the cache entry, each written whole
    -- before it takes its name
    keep ready (program, names) = do
        createDirectoryIfMissing True $ takeDirectory ready.executable
        copyFile program (ready.executable <> ".part")
        BS.writeFile (ready.replacements <> ".part") names
        renameFile (ready.replacements <> ".part") ready.replacements
        renameFile (ready.executable <> ".part") ready.executable
        pure ready {built = True}
    worktree folder = folder </> "wt"
    build folder sources = do
        let wt = worktree folder
            overlay = wt </> ".larp-tools"
        added <- git setup ["worktree", "add", "--detach", wt, T.unpack $ renderSha commit]
        case added of
            Left failure -> pure $ Left failure
            Right _ -> do
                forM_ sources $ \(to, bytes) -> do
                    createDirectoryIfMissing True $ takeDirectory $ overlay </> to
                    BS.writeFile (overlay </> to) bytes
                copyFile (wt </> "Cargo.lock") (overlay </> "shader-info" </> "Cargo.lock")
                listed <- git setup ["ls-tree", "--name-only", T.unpack (renderSha commit), "shaders/replace/"]
                case listed of
                    Left failure -> pure $ Left failure
                    Right names -> do
                        env <- getEnvironment
                        let target = folder </> "target"
                            cargoArgs =
                                ["build", "--release", "--offline", "--jobs", show placement.jobs, "--manifest-path", overlay </> "shader-info" </> "Cargo.toml"]
                            (program, args) = placeCommand placement "cargo" cargoArgs
                            cargoEnv = ("CARGO_TARGET_DIR", target) : filter ((/= "CARGO_TARGET_DIR") . fst) env
                        ran <- try $ readProcess $ setStdin nullStream $ setWorkingDir wt $ setEnv cargoEnv $ proc program args
                        pure $ case ran of
                            Left (e :: IOException) -> Left $ CannotRun $ "cargo could not be started: " <> describeIOProblem (ioProblem e)
                            Right (ExitSuccess, _, _) ->
                                Right (target </> "release" </> "shader-info", TE.encodeUtf8 $ T.unlines $ map baseName $ T.lines names)
                            Right (ExitFailure _, out, err) -> Left $ BuildFailed $ lastLines 30 (out <> err)
    baseName = snd . T.breakOnEnd "/"
    -- the worktree through git (so its record goes too), then the folder
    cleanUp folder = do
        _ <- git setup ["worktree", "remove", "--force", worktree folder]
        _ <- git setup ["worktree", "prune"]
        removeDirectoryRecursive folder


runIt :: Prepared -> Placement -> [String] -> IO (Either AdapterFailure [ByteString])
runIt prepared placement args = do
    env <- adapterEnvironment <$> getEnvironment
    let (program, placed) = placeCommand placement prepared.executable args
    ran <- try $ readProcess $ setStdin nullStream $ setEnv env $ proc program placed
    pure $ case ran of
        Left (e :: IOException) -> Left $ CannotRun $ "the adapter could not be started: " <> describeIOProblem (ioProblem e)
        Right (ExitSuccess, out, _) -> Right $ BC.lines $ LBS.toStrict out
        Right (ExitFailure code, _, err) -> Left $ AdapterExited code $ lastLines 20 err


text :: LBS.ByteString -> Text
text = TE.decodeUtf8With TE.lenientDecode . LBS.toStrict


-- | The last lines of some output, for an error.
lastLines :: Int -> LBS.ByteString -> Text
lastLines n out = case reverse $ take n $ reverse $ filter (not . T.null . T.strip) $ T.lines $ text out of
    [] -> "(no output)"
    ls -> T.intercalate "\n" ls
