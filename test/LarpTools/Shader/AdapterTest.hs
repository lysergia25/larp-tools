{- | The adapter's real interpreter, on a scratch git repository with a
stand-in @cargo@ and stand-in adapters (scripts): a revision resolved, a
build kept in the cache and taken from it, a failed build reported with
nothing left behind, the adapter's lines and its environment. And the
installed files: every file the adapter's sources take by @include!@ is
one 'adapterFiles' installs, and each is a data file of the package.
-}
module LarpTools.Shader.AdapterTest
    ( tests
    ) where

import Control.Exception (finally)
import Control.Monad (forM_, unless, when)
import Data.List (isInfixOf, isPrefixOf)
import Effectful (runEff)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist, listDirectory)
import System.Environment (lookupEnv, setEnv)
import System.FilePath (normalise, takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (proc, readProcessStdout_, runProcess_, setWorkingDir)
import Test.Tasty (DependencyType (..), TestTree, dependentTestGroup, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.Text qualified as T

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Cpu (Placement (..), Why (..))
import LarpTools.Forge.Types (Sha, mkSha, renderSha)
import LarpTools.Scripts (writeExecutable)
import LarpTools.Shader.Adapter
    ( AdapterFailure (..)
    , AdapterSetup (..)
    , Prepared (..)
    , adapterEnvironment
    , adapterFiles
    , cacheEntryName
    , prepareAdapter
    , resolveRevision
    , runAdapter
    , runShaderAdapterIO
    , sourcesKey
    )


anywhere :: Placement
anywhere = Placement Nothing Nothing 2 NoGame


tests :: TestTree
tests =
    testGroup
        "Shader.Adapter"
        [ testCase "every include! of the adapter's sources is an installed file, and every installed file a data file" $ do
            cabal <- map (dropWhile (== ' ')) . lines <$> readFile "larp-tools.cabal"
            forM_ adapterFiles $ \(from, _) -> do
                exists <- doesFileExist from
                unless exists $ assertFailure $ from <> " is not in the repository"
                unless (from `elem` cabal) $ assertFailure $ from <> " is not in larp-tools.cabal's data-files"
            forM_ [("rust/adapters/shader-info/src/main.rs", "shader-info/src/main.rs"), ("rust/adapters/shader-info/build.rs", "shader-info/build.rs")] $ \(file, placed) -> do
                text <- readFile file
                let included = [takeWhile (/= '"') rest | l <- lines text, Just rest <- [afterInclude l]]
                when (null included) $ assertFailure $ file <> " includes nothing"
                forM_ included $ \rel -> do
                    let target = normalise' (takeDirectory placed </> rel)
                    unless (target `elem` map snd adapterFiles) $ assertFailure $ file <> " includes " <> rel <> " (" <> target <> "), which is not installed"
        , testCase "the cache key: the same files the same key; any byte or place another" $ do
            let files = [("a/x.rs", "fn a() {}"), ("b/y.rs", "fn b() {}")]
            sourcesKey files @?= sourcesKey files
            sourcesKey files == sourcesKey [("a/x.rs", "fn a() {} "), ("b/y.rs", "fn b() {}")] @?= False
            sourcesKey files == sourcesKey [("a/z.rs", "fn a() {}"), ("b/y.rs", "fn b() {}")] @?= False
            -- the boundary between files counts
            sourcesKey [("a", "xy"), ("b", "z")] == sourcesKey [("a", "x"), ("b", "yz")] @?= False
            T.length (sourcesKey files) @?= 64
        , testCase "the adapter's environment has no LARP_ or XAB_ variables, and the rest" $
            adapterEnvironment [("LARP_LOOP_EXIT", "1"), ("PATH", "/bin"), ("XAB_NVIDIA", "1"), ("HOME", "/h"), ("NOT_LARP_X", "1")]
                @?= [("PATH", "/bin"), ("HOME", "/h"), ("NOT_LARP_X", "1")]
        , testCase "a revision resolved in the checkout; one that is not there refused" $
            withRepo $ \repo cache -> do
                let setup = AdapterSetup {checkout = repo, cacheDir = cache, installed = pure}
                commit <- assertRight =<< runEff (runShaderAdapterIO setup $ resolveRevision "HEAD")
                head' <- T.strip . T.pack . LBC.unpack <$> readProcessStdout_ (setWorkingDir repo $ proc "git" ["rev-parse", "HEAD"])
                renderSha commit @?= head'
                failure <- assertLeft =<< runEff (runShaderAdapterIO setup $ resolveRevision "no-such-branch")
                case failure of
                    GitRefused why -> assertContains "no-such-branch" why
                    other -> assertFailure $ show other
        , -- (one after the other: each puts its own stand-in cargo first on the PATH)
          dependentTestGroup
            "builds"
            AllFinish
            [ testCase "a build: the stand-in cargo's program and the replacement names kept; the second run takes them from the cache; nothing else left" $
                withRepo $ \repo cache -> withCargo "release" $ do
                    let setup = AdapterSetup {checkout = repo, cacheDir = cache, installed = pure}
                    commit <- assertRight =<< runEff (runShaderAdapterIO setup $ resolveRevision "HEAD")
                    first' <- assertRight =<< runEff (runShaderAdapterIO setup $ prepareAdapter commit anywhere)
                    first'.built @?= True
                    BS.readFile first'.executable >>= (@?= "built by the stand-in\n")
                    BS.readFile first'.replacements >>= (@?= "0123456789abcdef.compute.hlsl\n0123456789abcdef.compute.views\n")
                    again <- assertRight =<< runEff (runShaderAdapterIO setup $ prepareAdapter commit anywhere)
                    again @?= first' {built = False}
                    -- the cache holds the one entry; the build folder and its worktree are gone
                    entries <- listDirectory (cache </> "shader-info")
                    [e | e <- entries, "build-" `isPrefixOf` e] @?= []
                    length entries @?= 1
                    worktrees <- readProcessStdout_ (setWorkingDir repo $ proc "git" ["worktree", "list"])
                    length (LBC.lines worktrees) @?= 1
                    -- what the stand-in saw: the overlay in place, with the revision's lock
                    seen <- readFile (cache </> "seen.txt")
                    assertContains "Cargo.lock present" (T.pack seen)
                    assertContains "main.rs present" (T.pack seen)
            , testCase "a failed build: cargo's last lines, nothing cached, nothing left behind" $
                withRepo $ \repo cache -> withCargo "fail" $ do
                    let setup = AdapterSetup {checkout = repo, cacheDir = cache, installed = pure}
                    commit <- assertRight =<< runEff (runShaderAdapterIO setup $ resolveRevision "HEAD")
                    failure <- assertLeft =<< runEff (runShaderAdapterIO setup $ prepareAdapter commit anywhere)
                    case failure of
                        BuildFailed out -> assertContains "error[E0425]: cannot find value" out
                        other -> assertFailure $ show other
                    entries <- listDirectory (cache </> "shader-info")
                    entries @?= []
                    worktrees <- readProcessStdout_ (setWorkingDir repo $ proc "git" ["worktree", "list"])
                    length (LBC.lines worktrees) @?= 1
            ]
        , testCase "a run: the adapter's lines, without LARP_ variables; a failing adapter's stderr" $
            withSystemTempDirectory "adapter-run" $ \dir -> do
                let script = dir </> "shader-info"
                writeExecutable script "#!/bin/sh\necho \"args $*\"\necho \"larp $(env | grep -c '^LARP_')\"\n[ \"$1\" = fail ] && { echo 'shader-info: broken' >&2; exit 2; }\nexit 0\n"
                setEnv "LARP_SHADER_INFO_TEST" "1"
                let prepared = Prepared {commit = undefinedSha, executable = script, replacements = dir </> "r.txt", built = False}
                    setup = AdapterSetup {checkout = dir, cacheDir = dir, installed = pure}
                lines' <- assertRight =<< runEff (runShaderAdapterIO setup $ runAdapter prepared anywhere ["--all", "x"])
                lines' @?= ["args --all x", "larp 0"]
                -- positive control: the variable is there for this process
                lookupEnv "LARP_SHADER_INFO_TEST" >>= (@?= Just "1")
                failure <- assertLeft =<< runEff (runShaderAdapterIO setup $ runAdapter prepared anywhere ["fail"])
                failure @?= AdapterExited 2 "shader-info: broken"
        , testCase "a cache entry is named by the commit and the key" $
            cacheEntryName undefinedSha "0123456789abcdef0123" @?= "aaaaaaaaaaaa-0123456789ab"
        ]
  where
    afterInclude l = case breakOn "include!(\"" l of
        Just rest | not ("concat!" `isInfixOf` l) -> Just rest
        _ -> Nothing
    breakOn needle hay = case [drop (length needle) t | t <- tailsOf hay, needle `isPrefixOf` t] of
        t : _ -> Just t
        [] -> Nothing
    tailsOf s = case s of
        [] -> [[]]
        _ : rest -> s : tailsOf rest
    normalise' = joinParts . foldl step [] . splitOn' . normalise
    step acc ".." = take (length acc - 1) acc
    step acc "." = acc
    step acc part = acc <> [part]
    splitOn' p = case break (== '/') p of
        (a, []) -> [a]
        (a, _ : rest) -> a : splitOn' rest
    joinParts = foldr1 (\a b -> a <> "/" <> b)


undefinedSha :: Sha
undefinedSha = either (error . T.unpack) id $ mkSha "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"


-- | A scratch repository with a commit (a Cargo.lock, two replacement
-- files, one other file in the folder above), and a cache folder.
withRepo :: (FilePath -> FilePath -> IO a) -> IO a
withRepo act = withSystemTempDirectory "shader-adapter" $ \dir -> do
    let repo = dir </> "larp"
        cache = dir </> "cache"
        git args = runProcess_ $ setWorkingDir repo $ proc "git" (["-c", "user.name=t", "-c", "user.email=t@example.invalid", "-c", "commit.gpgsign=false"] <> args)
    createDirectoryIfMissing True (repo </> "shaders/replace")
    createDirectoryIfMissing True cache
    writeFile (repo </> "Cargo.lock") "# a lock\n"
    writeFile (repo </> "shaders/replace/0123456789abcdef.compute.hlsl") "// hlsl\n"
    writeFile (repo </> "shaders/replace/0123456789abcdef.compute.views") "view\n"
    writeFile (repo </> "shaders/other.txt") "not a replacement\n"
    git ["init", "-q", "-b", "main"]
    git ["add", "."]
    git ["commit", "-q", "-m", "one"]
    exists <- doesDirectoryExist repo
    if exists then act repo cache else fail "no repo"


-- | Run with a stand-in @cargo@ first on the PATH: @release@ writes a
-- program where cargo would and notes what it saw in the overlay; @fail@
-- prints an error and exits 101.
withCargo :: String -> IO a -> IO a
withCargo mode act = withSystemTempDirectory "fake-cargo" $ \bin -> do
    writeExecutable (bin </> "cargo") $ case mode of
        "release" ->
            unlines
                [ "#!/bin/sh"
                , "manifest=''; while [ $# -gt 0 ]; do [ \"$1\" = --manifest-path ] && manifest=$2; shift; done"
                , "dir=$(dirname \"$manifest\")"
                , "cache=$(dirname \"$(dirname \"$CARGO_TARGET_DIR\")\")/.."
                , "{ [ -f \"$dir/Cargo.lock\" ] && echo 'Cargo.lock present'; [ -f \"$dir/src/main.rs\" ] && echo 'main.rs present'; } > \"$cache/seen.txt\""
                , "mkdir -p \"$CARGO_TARGET_DIR/release\" && echo 'built by the stand-in' > \"$CARGO_TARGET_DIR/release/shader-info\""
                ]
        _ -> "#!/bin/sh\necho '   Compiling shader-info v0.0.0'\necho 'error[E0425]: cannot find value `x` in this scope' >&2\nexit 101\n"
    path <- lookupEnv "PATH"
    setEnv "PATH" $ bin <> maybe "" (":" <>) path
    act `finally` maybe (pure ()) (setEnv "PATH") path
