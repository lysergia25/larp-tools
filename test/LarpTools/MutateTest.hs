{- | @mutate@ on a fake world (copies, steps and the machine scripted, the
calls recorded, threads real), then once for real: a scratch git
repository with a shell test, built and tested in worktrees.

Each scenario checks the outcome and the calls: what ran before what,
that a refusal or a failing baseline stops what comes after it, that
every copy made is removed (also when a step throws), and that results
keep the plan's order whatever order they finish in.
-}
module LarpTools.MutateTest
    ( tests
    ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.STM (TVar, atomically, modifyTVar', newTVarIO, readTVarIO)
import Control.Exception (ErrorCall (..), SomeException, throwIO, try)
import Control.Monad (when)
import Data.ByteString (ByteString)
import Data.List (sort)
import Data.Map.Strict (Map)
import Data.Text (Text)
import Effectful (Eff, IOE, liftIO, runEff, (:>))
import Effectful.Dispatch.Dynamic (interpret_)
import GHC.Clock (getMonotonicTime)
import Numeric.Natural (Natural)
import System.Directory (doesFileExist, listDirectory, removeFile)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process.Typed (proc, readProcessStdout_, runProcess_, setWorkingDir)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertBool, assertFailure, testCase, (@?=))

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Assert (assertContains, assertRight)
import LarpTools.Cpu (Cpus (..), GameState (..), Machine (..), Placement (..), Why (..))
import LarpTools.Cpu.CoreChoice (CoreChoice (..), CpuSet, parseCpuSet)
import LarpTools.Mutate (MutateError (..), MutateInput (..), mutate)
import LarpTools.Mutate.Plan (Mutant (..), Plan, Refusal (..), TestName (..), parsePlan, renderMutantId, sourcePath)
import LarpTools.Mutate.PlanTest (planOf)
import LarpTools.Mutate.Verdict
    ( MutantResult (..)
    , Outcome (..)
    , Report (..)
    , Step (..)
    , StepExit (..)
    , StepKind (..)
    , StepRecord (..)
    , StepResult (..)
    , Verdict (..)
    , outcomeExitCode
    )
import LarpTools.Mutate.Work (Copy (..), SnapshotFailure (..), Source (..), SourceKind (..), Work (..), runWorkIO)
import LarpTools.Pool (runPoolIO)
import LarpTools.Scripts (writeExecutable)


-- | How a scripted step ends.
data FakeStep = FakeStep
    { ends :: StepExit
    , takes :: Double
    , delayMs :: Int
    , explode :: Bool
    -- ^ Throw instead of answering, as a broken interpreter would.
    }


passes :: FakeStep
passes = FakeStep {ends = Exited 0, takes = 1, delayMs = 0, explode = False}


failsWith :: Int -> FakeStep
failsWith code = passes {ends = Exited code}


-- | The world: the original's files, the snapshot, copies that cannot be
-- made, and each step's end by copy name and kind.
data Script = Script
    { files :: Map FilePath ByteString
    , snapshot :: Either SnapshotFailure SourceKind
    , failCopy :: [String]
    , answer :: String -> StepKind -> FakeStep
    }


script :: Script
script =
    Script
        { files = Map.fromList [("lib.sh", "a = x + y\nb = x * y\nc = x / y\n")]
        , snapshot = Right GitSource {top = "/orig", inside = "", commit = "abc"}
        , failCopy = []
        , answer = \_ _ -> passes
        }


data Call
    = Snapshot
    | Made String
    | Wrote String FilePath ByteString
    | Started String StepKind (Maybe Double) Placement [(String, String)]
    | Finished String StepKind
    | Removed String
    deriving stock (Eq, Show)


runWorkFake :: (IOE :> es) => Script -> TVar [Call] -> TVar (Int, Int) -> Eff (Work : es) a -> Eff es a
runWorkFake world calls flight = interpret_ $ \case
    ReadOriginal _ path -> pure $ Right $ Map.lookup (sourcePath path) world.files
    TakeSnapshot folder -> do
        record Snapshot
        pure $ (\k -> Source {original = folder, sourceKind = k}) <$> world.snapshot
    MakeCopy _ name
        | name `elem` world.failCopy -> pure $ Left "disk full"
        | otherwise -> do
            record $ Made name
            pure $ Right Copy {name, root = "/w/copies/" <> name, folder = "/w/copies/" <> name, worktreeOf = Just "/orig"}
    WriteCopyFile copy path _ new -> do
        record $ Wrote copy.name (sourcePath path) new
        pure $ Right ()
    RunStep copy placement env _ step limit -> do
        let s = world.answer copy.name step.kind
        record $ Started copy.name step.kind limit placement env
        liftIO $ atomically $ modifyTVar' flight $ \(now, most) -> (now + 1, max most (now + 1))
        liftIO $ threadDelay $ s.delayMs * 1000
        liftIO $ atomically $ modifyTVar' flight $ \(now, most) -> (now - 1, most)
        when s.explode $ liftIO $ throwIO $ ErrorCall "the interpreter broke"
        record $ Finished copy.name step.kind
        pure StepResult {exit = s.ends, seconds = s.takes, outputTail = ["tail of " <> T.pack copy.name], logFile = "/w/logs/" <> copy.name}
    RemoveCopy copy -> Right () <$ record (Removed copy.name)
    Note _ -> pure ()
  where
    record c = liftIO $ atomically $ modifyTVar' calls (c :)


-- | A machine with the game state given: 32 CPUs, 16-31 efficient.
runMachineFake :: GameState -> Eff (Machine : es) a -> Eff es a
runMachineFake game = interpret_ $ \case
    AskGame -> pure game
    AskCpus -> pure Cpus {online = cpuList "0-31", efficient = Just $ cpuList "16-31"}


cpuList :: Text -> CpuSet
cpuList = either (error . T.unpack) id . parseCpuSet


-- | Run @mutate@ on the fakes: its result (or what it threw), the calls
-- in order, and the most steps that ran at once.
scenario :: GameState -> Script -> MutateInput -> IO (Either SomeException (Either MutateError Outcome), [Call], Int)
scenario game world asked = do
    calls <- newTVarIO []
    flight <- newTVarIO (0, 0)
    result <- try $ runEff . runMachineFake game . runWorkFake world calls flight . runPoolIO $ mutate asked
    (,,) result . reverse <$> readTVarIO calls <*> (snd <$> readTVarIO flight)


-- | A plan: build and test commands, the mutants (id, from, to) of
-- @lib.sh@.
planWith :: [(Text, Maybe Text)] -> [(Text, Text, Text)] -> Plan
planWith changes ms =
    either (error . show) id $
        parsePlan $
            planOf (("test", Just "test = [\"test\"]\nbuild = [\"build\"]") : changes ++ [("[[mutant]]", Nothing), ("id", Nothing), ("file", Nothing), ("from", Nothing), ("to", Nothing)])
                <> T.concat ["[[mutant]]\nid = \"" <> i <> "\"\nfile = \"lib.sh\"\nfrom = \"" <> f <> "\"\nto = \"" <> t <> "\"\n" | (i, f, t) <- ms]


input :: Plan -> MutateInput
input plan = inputWith plan (Just 1) Nothing False


-- | With these jobs, timeout and keep.
inputWith :: Plan -> Maybe Natural -> Maybe Natural -> Bool -> MutateInput
inputWith plan jobs timeout keep = MutateInput {plan, folder = "/orig", cores = AutoCores, jobs, timeout, keep, work = "/w"}


three :: Plan
three = planWith [] [("M1", "x + y", "x - y"), ("M2", "x * y", "x / y"), ("M3", "x / y", "x // y")]


ran :: (Either SomeException (Either MutateError Outcome), [Call], Int) -> IO Report
ran (result, _, _) = case result of
    Right (Right (Ran report)) -> pure report
    other -> assertFailure $ "expected a run, got " <> show (fmap (fmap outcomeExitCode) other)


verdictsOf :: Report -> [(Text, Verdict)]
verdictsOf r = [(renderMutantId m.mutant.mutantId, m.verdict) | m <- r.results]


made, removed :: [Call] -> [String]
made cs = sort [n | Made n <- cs]
removed cs = sort [n | Removed n <- cs]


tests :: TestTree
tests = testGroup "Mutate" [fakeTests, realTests]


fakeTests :: TestTree
fakeTests =
    testGroup
        "on fakes"
        [ testCase "killed, survived and no compile told apart; the baseline first; every copy removed" $ do
            let world =
                    script
                        { answer = \copy kind -> case (copy, kind) of
                            ("001-M1", TestStep) -> failsWith 1
                            ("003-M3", BuildStep) -> failsWith 1
                            _ -> passes
                        }
            s@(_, calls, _) <- scenario GameIdle world $ input three
            report <- ran s
            verdictsOf report @?= [("M1", Killed), ("M2", Survived), ("M3", NoCompile)]
            outcomeExitCode (Ran report) @?= 1
            take 2 calls @?= [Snapshot, Made "baseline"]
            -- the baseline is removed before any mutant's copy is made
            let firstMutant = length $ takeWhile (/= Made "001-M1") calls
            assertBool "baseline removed first" $ Removed "baseline" `elem` take firstMutant calls
            made calls @?= removed calls
            -- one at a time, in whatever order the threads take the slot
            sort [n | Wrote n _ _ <- calls] @?= ["001-M1", "002-M2", "003-M3"]
            -- no test runs after a failed build
            [k | Started "003-M3" k _ _ _ <- calls] @?= [BuildStep]
        , testCase "the edit written is the mutant's, the rest of the file kept" $ do
            (_, calls, _) <- scenario GameIdle script $ input three
            [b | Wrote "001-M1" "lib.sh" b <- calls] @?= ["a = x - y\nb = x * y\nc = x / y\n"]
        , testCase "a from that is not there once: refused before any copy or step" $ do
            let plan = planWith [] [("M1", "x + y", "x - y"), ("M2", "nowhere", "x"), ("M3", "x", "z")]
            (result, calls, _) <- scenario GameIdle script $ input plan
            case result of
                Right (Right (PlanRefused refused)) -> do
                    [(renderMutantId m.mutantId, r) | (m, r) <- refused] @?= [("M2", FromCount 0), ("M3", FromCount 3)]
                    outcomeExitCode (PlanRefused refused) @?= 2
                other -> assertFailure $ show $ fmap (fmap outcomeExitCode) other
            calls @?= [Snapshot]
            -- the positive control: the same plan without them runs
            s <- scenario GameIdle script $ input $ planWith [] [("M1", "x + y", "x - y")]
            _ <- ran s
            pure ()
        , testCase "a failing baseline stops the run: exit 3, no mutant's copy" $ do
            let world = script {answer = \copy kind -> if copy == "baseline" && kind == TestStep then failsWith 1 else passes}
            (result, calls, _) <- scenario GameIdle world $ input three
            case result of
                Right (Right o@(BaselineBroke _ r)) -> do
                    r.step.kind @?= TestStep
                    outcomeExitCode o @?= 3
                other -> assertFailure $ show $ fmap (fmap outcomeExitCode) other
            made calls @?= ["baseline"]
            removed calls @?= ["baseline"]
        , testCase "a baseline whose build fails is a failing baseline too" $ do
            let world = script {answer = \copy kind -> if copy == "baseline" && kind == BuildStep then failsWith 2 else passes}
            (result, _, _) <- scenario GameIdle world $ input three
            case result of
                Right (Right (BaselineBroke _ r)) -> r.step.kind @?= BuildStep
                other -> assertFailure $ show $ fmap (fmap outcomeExitCode) other
        , testCase "a timeout is its own verdict; the limit is what the steps before left" $ do
            let world =
                    script
                        { answer = \copy kind -> case (copy, kind) of
                            ("002-M2", TestStep) -> passes {ends = TimedOut, takes = 80}
                            ("baseline", _) -> passes {takes = 1.5}
                            _ -> passes {takes = 4}
                        }
            s@(_, calls, _) <- scenario GameIdle world $ input three
            report <- ran s
            verdictsOf report @?= [("M1", Survived), ("M2", StepTimedOut TestStep), ("M3", Survived)]
            -- no --timeout: the baseline runs unlimited, the mutants get
            -- ten times its 3 s and a minute, less what each step used
            report.timeout @?= 90
            [l | Started "baseline" _ l _ _ <- calls] @?= [Nothing, Nothing]
            [l | Started "002-M2" _ l _ _ <- calls] @?= [Just 90, Just 86]
        , testCase "--timeout limits the baseline too" $ do
            (_, calls, _) <- scenario GameIdle script (inputWith three (Just 1) (Just 30) False)
            [l | Started "baseline" _ l _ _ <- calls] @?= [Just 30, Just 29]
        , testCase "side by side: at most --jobs at once, results in the plan's order" $ do
            let plan = planWith [] [("S1", "a = ", "a := "), ("F2", "b = ", "b := "), ("S3", "c = ", "c := "), ("F4", "x + y", "x - y")]
                world =
                    script
                        { answer = \copy kind -> case (copy, kind) of
                            ("001-S1", TestStep) -> passes {delayMs = 600}
                            ("003-S3", TestStep) -> passes {delayMs = 600}
                            (_, TestStep) | copy /= "baseline" -> (failsWith 1) {delayMs = 20}
                            _ -> passes
                        }
            s@(_, calls, most) <- scenario GameIdle world (inputWith plan (Just 2) Nothing False)
            report <- ran s
            map fst (verdictsOf report) @?= ["S1", "F2", "S3", "F4"]
            map snd (verdictsOf report) @?= [Survived, Killed, Survived, Killed]
            most @?= 2
            -- the fast one finished before the slow one that started first
            let finished = [n | Finished n TestStep <- calls, n /= "baseline"]
            assertBool ("finished out of order: " <> show finished) $ finished /= ["001-S1", "002-F2", "003-S3", "004-F4"]
            made calls @?= removed calls
        , testCase "a step that throws: the run fails, and every copy made is removed" $ do
            let world =
                    script
                        { answer = \copy kind -> case (copy, kind) of
                            ("002-M2", TestStep) -> passes {explode = True, delayMs = 50}
                            (c, TestStep) | c /= "baseline" -> passes {delayMs = 500}
                            _ -> passes
                        }
            (result, calls, _) <- scenario GameIdle world (inputWith three (Just 3) Nothing False)
            case result of
                Left e -> assertContains "the interpreter broke" $ T.pack $ show e
                Right other -> assertFailure $ "expected the exception, got " <> show (fmap outcomeExitCode other)
            -- the others may be cancelled before or after making a copy
            assertBool "the baseline and the failing mutant's copy were made" $ length (made calls) >= 2
            made calls @?= removed calls
        , testCase "a copy that cannot be made: that mutant is broken, the rest run" $ do
            let world = script {failCopy = ["002-M2"]}
            s@(_, calls, _) <- scenario GameIdle world $ input three
            report <- ran s
            case verdictsOf report of
                [("M1", Survived), ("M2", Broken why), ("M3", Survived)] -> assertContains "disk full" why
                other -> assertFailure $ show other
            made calls @?= removed calls
        , testCase "a baseline copy that cannot be made: an error, nothing else runs" $ do
            (result, calls, _) <- scenario GameIdle script {failCopy = ["baseline"]} $ input three
            case result of
                Right (Left (BaselineCopyFailed why)) -> assertContains "disk full" why
                other -> assertFailure $ show $ fmap (fmap outcomeExitCode) other
            [c | c@(Started {}) <- calls] @?= []
        , testCase "--keep: nothing removed, the report names the work folder" $ do
            s@(_, calls, _) <- scenario GameIdle script (inputWith three (Just 1) Nothing True)
            report <- ran s
            removed calls @?= []
            report.kept @?= Just "/w"
        , testCase "the CPU policy: the game runs, so the efficiency cores at nice 19, a quarter of them at once" $ do
            s@(_, calls, _) <- scenario GameRuns script (inputWith three Nothing Nothing False)
            report <- ran s
            report.placement @?= Placement {cpus = Just $ cpuList "16-31", niceness = Just 19, jobs = 16, why = ForTheGame}
            report.jobs @?= 3
            assertBool "every step placed so" $ and [p == report.placement | Started _ _ _ p _ <- calls]
            -- the positive control: idle, every CPU
            s' <- scenario GameIdle script (inputWith three Nothing Nothing False)
            report' <- ran s'
            report'.placement.cpus @?= Nothing
        , testCase "a step sees the original, its copy and the mutant's id" $ do
            (_, calls, _) <- scenario GameIdle script $ input three
            case [e | Started "001-M1" TestStep _ _ e <- calls] of
                [env] -> do
                    lookup "MUTATE_ORIGINAL" env @?= Just "/orig"
                    lookup "MUTATE_COPY" env @?= Just "/w/copies/001-M1"
                    lookup "MUTATE_ID" env @?= Just "M1"
                other -> assertFailure $ show other
            [lookup "MUTATE_ID" e | Started "baseline" TestStep _ _ e <- calls] @?= [Just "baseline"]
        , testCase "a mutant that expects a named test: that test alone decides it" $ do
            let plan =
                    either (error . show) id $
                        parsePlan $
                            T.unlines
                                [ "folder = \".\""
                                , "test = [\"test\"]"
                                , "build = [\"build\"]"
                                , "test-one = [\"one\", \"{test}\"]"
                                , "[[mutant]]\nid = \"N\"\nfile = \"lib.sh\"\nfrom = \"x + y\"\nto = \"x - y\"\nexpect = { test = \"adds\" }"
                                ]
                world =
                    script
                        { answer = \copy kind -> case (copy, kind) of
                            ("001-N", NamedTestStep _) -> failsWith 1
                            _ -> passes
                        }
            s@(_, calls, _) <- scenario GameIdle world $ input plan
            report <- ran s
            verdictsOf report @?= [("N", Killed)]
            [k | Started "001-N" k _ _ _ <- calls] @?= [BuildStep, NamedTestStep (TestName "adds")]
            [k | Started "baseline" k _ _ _ <- calls] @?= [BuildStep, TestStep, NamedTestStep (TestName "adds")]
        ]


------------------------------------------------------------------------
-- For real

-- | A git repository: @lib.sh@ committed with a wrong @add@, fixed in the
-- working tree; @test.sh@ added with @git add -N@ (which @git stash@
-- cannot take) and the @cases.sh@ it reads untracked: only a copy of the
-- folder as it is now passes.
scratchRepo :: FilePath -> IO ()
scratchRepo dir = do
    let git args = runProcess_ $ setWorkingDir dir $ proc "git" args
    git ["init", "--quiet", "--initial-branch=main"]
    git ["config", "user.email", "t@example.invalid"]
    git ["config", "user.name", "t"]
    BS.writeFile (dir </> ".gitignore") "out/\n"
    BS.writeFile (dir </> "lib.sh") $ libSh "$1 * $2"
    git ["add", "lib.sh", ".gitignore"]
    git ["commit", "--quiet", "-m", "lib"]
    BS.writeFile (dir </> "lib.sh") $ libSh "$1 + $2"
    BS.writeFile (dir </> "test.sh") testSh
    BS.writeFile (dir </> "cases.sh") casesSh
    git ["add", "--intent-to-add", "test.sh"]
  where
    libSh add =
        BS.concat
            [ "add() { echo $(( " <> add <> " )); }\n"
            , "is_even() { [ $(( $1 % 2 )) -eq 0 ]; }\n"
            , "double() { echo $(( $1 * 2 )); }\n"
            ]
    casesSh =
        "t_add() { [ \"$(add 2 3)\" = 5 ]; }\n\
        \t_even() { is_even 4 && ! is_even 3; }\n"
    testSh =
        "#!/bin/sh\n\
        \. ./lib.sh\n\
        \. ./cases.sh\n\
        \fail=0\n\
        \for t in ${1:-t_add t_even}; do $t || { echo \"FAIL $t\"; fail=1; }; done\n\
        \exit $fail\n"


realPlan :: FilePath -> Text
realPlan tick =
    T.unlines
        [ "folder = \".\""
        , "build = [\"sh\", \"-n\", \"lib.sh\"]"
        , "test = [\"sh\", \"test.sh\"]"
        , "test-one = [\"sh\", \"test.sh\", \"{test}\"]"
        , "[[mutant]]\nid = \"kill\"\nfile = \"lib.sh\"\nfrom = \"$1 + $2\"\nto = \"$1 - $2\""
        , "[[mutant]]\nid = \"survive\"\nfile = \"lib.sh\"\nfrom = \"$1 * 2\"\nto = \"$1 * 3\""
        , "[[mutant]]\nid = \"nocompile\"\nfile = \"lib.sh\"\nfrom = \"add() {\"\nto = \"add() {{ (\""
        , "[[mutant]]\nid = \"named\"\nfile = \"lib.sh\"\nfrom = \"-eq 0\"\nto = \"-ne 0\"\nexpect = { test = \"t_even\" }"
        , "[[mutant]]\nid = \"loop\"\nfile = \"lib.sh\"\nfrom = \"add() { echo\"\nto = \"add() { ( while :; do : > '"
            <> T.pack tick
            <> "'; sleep 0.1; done ); echo\""
        ]


realTests :: TestTree
realTests =
    testGroup
        "for real"
        [ testCase "a scratch git repository: every verdict, the original untouched, nothing left behind" $
            withSystemTempDirectory "mutate-real" $ \tmp -> do
                let repo = tmp </> "repo"
                    work = tmp </> "work"
                    tick = tmp </> "tick"
                runProcess_ $ proc "mkdir" ["-p", repo, work]
                scratchRepo repo
                let state =
                        (,,,,)
                            <$> BS.readFile (repo </> "lib.sh")
                            <*> gitOut repo ["for-each-ref"]
                            <*> gitOut repo ["status", "--porcelain"]
                            <*> gitOut repo ["worktree", "list", "--porcelain"]
                            <*> BS.readFile (repo </> ".git" </> "index")
                before <- state
                plan <- assertRight $ parsePlan $ realPlan tick
                start <- getMonotonicTime
                result <- runEff . runMachineFake GameIdle . runWorkIO work quiet . runPoolIO $ mutate MutateInput {plan, folder = repo, cores = AllCores, jobs = Just 3, timeout = Just 4, keep = False, work}
                end <- getMonotonicTime
                outcome <- assertRight result
                report <- case outcome of
                    Ran r -> pure r
                    other -> assertFailure $ "expected a run: " <> show other
                verdictsOf report @?= [("kill", Killed), ("survive", Survived), ("nocompile", NoCompile), ("named", Killed), ("loop", StepTimedOut TestStep)]
                report.gitCopies @?= True
                assertBool ("the timeout stopped the loop: " <> show (end - start)) $ end - start < 30
                -- the loop's own child was killed with its group: the tick stops
                tickSeen <- doesFileExist tick
                when tickSeen $ removeFile tick
                threadDelay 400000
                doesFileExist tick >>= assertBool "the loop still runs" . not
                -- the original is as it was: its files, its status, its worktrees
                after <- state
                after @?= before
                gitOut repo ["stash", "list"] >>= (@?= "")
                listDirectory (work </> "copies") >>= (@?= [])
                -- the step's output is in the result
                case [m | m <- report.results, m.verdict == Killed] of
                    m : _ -> fmap (.result.outputTail) m.decidedBy @?= Just ["FAIL t_add"]
                    [] -> assertFailure "no kill"
        , testCase "a folder outside git is copied whole; a baseline that fails stops the run" $
            withSystemTempDirectory "mutate-plain" $ \tmp -> do
                let folder = tmp </> "plain"
                    work = tmp </> "work"
                runProcess_ $ proc "mkdir" ["-p", folder, work]
                writeExecutable (folder </> "test.sh") "#!/bin/sh\ngrep -q good data.txt\n"
                BS.writeFile (folder </> "data.txt") "good\n"
                plan <- assertRight $ parsePlan $ T.unlines ["folder = \".\"", "test = [\"./test.sh\"]", "[[mutant]]\nid = \"m\"\nfile = \"data.txt\"\nfrom = \"good\"\nto = \"bad\""]
                let run' = runEff . runMachineFake GameIdle . runWorkIO work quiet . runPoolIO . mutate
                    base = MutateInput {plan, folder, cores = AllCores, jobs = Just 1, timeout = Nothing, keep = False, work}
                run' base >>= assertRight >>= \case
                    Ran r -> do
                        r.gitCopies @?= False
                        verdictsOf r @?= [("m", Killed)]
                    other -> assertFailure $ show other
                BS.readFile (folder </> "data.txt") >>= (@?= "good\n")
                -- the same folder with a test that cannot pass
                BS.writeFile (folder </> "data.txt") "good\nbad\n"
                writeExecutable (folder </> "test.sh") "#!/bin/sh\nexit 1\n"
                run' base >>= assertRight >>= \case
                    BaselineBroke _ r -> r.result.exit @?= Exited 1
                    other -> assertFailure $ show other
                listDirectory (work </> "copies") >>= (@?= [])
        , testCase "a folder that is not there: said so, before any file is read" $
            withSystemTempDirectory "mutate-none" $ \tmp -> do
                plan <- assertRight $ parsePlan $ planOf []
                result <- runEff . runMachineFake GameIdle . runWorkIO tmp quiet . runPoolIO $ mutate MutateInput {plan, folder = tmp </> "nowhere", cores = AllCores, jobs = Just 1, timeout = Nothing, keep = False, work = tmp}
                result @?= Left (NoFolder $ tmp </> "nowhere")
        ]
  where
    quiet _ = pure ()
    gitOut dir args = LBS.toStrict <$> readProcessStdout_ (setWorkingDir dir $ proc "git" args)
