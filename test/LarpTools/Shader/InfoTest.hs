{- | @shader info@ on fakes: a fake adapter that answers like the real one
(its lines for the hashes asked, @missing@ for the rest) and a fake
machine. Each scenario checks the report and the calls: where the work
ran, what was built and run, and that a refusal stops before what comes
after it. Every refusal has a positive control beside it.
-}
module LarpTools.Shader.InfoTest
    ( tests
    , FakeAdapter (..)
    , FakeRun (..)
    , Call (..)
    , runFakes
    , fakeWorld
    , exampleHello
    , fakeProgram
    , hashOf
    , sha
    ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Map.Strict (Map)
import Data.Text (Text)
import Effectful (Eff, runPureEff)
import Effectful.Dispatch.Dynamic (interpret_)
import Effectful.State.Static.Local (State, modify, runState)
import Numeric.Natural (Natural)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Assert (assertRight)
import LarpTools.Cpu (CoreChoice (..), Cpus (..), GameState (..), Machine (..), Placement (..), Why (..), parseCpuSet)
import LarpTools.Forge.Types (Sha, mkSha)
import LarpTools.Shader.Adapter (AdapterFailure (..), Prepared (..), ShaderAdapter (..))
import LarpTools.Shader.Info
    ( Change (..)
    , InfoError (..)
    , InfoInput (..)
    , InfoReport (..)
    , ProgramReport (..)
    , Revision (..)
    , Selection (..)
    , Side (..)
    , adapterArgs
    , compareTranslations
    , reportExitCode
    , shaderInfo
    )
import LarpTools.Shader.Protocol
    ( CapKind (..)
    , Count (..)
    , Hello (..)
    , LoopFact (..)
    , Loops (..)
    , Message (..)
    , ProgramHash
    , ProgramInfo (..)
    , ProtocolError (..)
    , Stage (..)
    , StageLimits (..)
    , Translation (..)
    , encodeMessage
    , mkProgramHash
    , renderProgramHash
    )
import LarpTools.Shader.Settings (Settings (..), Vendor (..), Wave (..), noOverrides, resolveSettings)


-- | What the fake adapter knows of a commit.
data FakeRun = FakeRun
    { hello :: Hello
    , programs :: [ProgramInfo]
    , containers :: Natural
    , cut :: Bool
    -- ^ Stop before @done@, as a crashed adapter does.
    }


data FakeAdapter = FakeAdapter
    { revisions :: Map Text Sha
    , builds :: Map Sha AdapterFailure
    -- ^ Commits whose adapter does not build.
    , runs :: Map Sha FakeRun
    , game :: GameState
    , cpus :: Cpus
    }


-- | What the command asked, in order.
data Call
    = Resolved Text
    | Built Sha Placement
    | Ran Sha Placement [String]
    deriving stock (Eq, Show)


runFakes :: FakeAdapter -> Eff '[ShaderAdapter, Machine, State [Call]] a -> (a, [Call])
runFakes world act = fmap reverse $ runPureEff $ runState [] $ machine $ adapter act
  where
    machine = interpret_ $ \case
        AskGame -> pure world.game
        AskCpus -> pure world.cpus
    adapter = interpret_ $ \case
        ResolveRevision rev -> do
            modify (Resolved rev :)
            pure $ maybe (Left $ GitRefused $ "not a commit: " <> rev) Right $ Map.lookup rev world.revisions
        PrepareAdapter commit placement -> do
            modify (Built commit placement :)
            pure $ case Map.lookup commit world.builds of
                Just failure -> Left failure
                Nothing -> Right Prepared {commit, executable = "/cache/x/shader-info", replacements = "/cache/x/replacements.txt", built = True}
        RunAdapter prepared placement args -> do
            modify (Ran prepared.commit placement args :)
            pure $ case Map.lookup prepared.commit world.runs of
                Nothing -> Left $ AdapterExited 2 "shader-info: no such run"
                Just run -> Right $ answer run args


-- | The lines the adapter prints for these arguments: every program for
-- @--all@, else each hash asked (@missing@ where it has none).
answer :: FakeRun -> [String] -> [ByteString]
answer run args =
    [encodeMessage $ MsgHello 1 run.hello]
        <> map encodeMessage body
        <> [encodeMessage $ MsgDone (fromIntegral $ length [() | MsgProgram _ <- body]) run.containers | not run.cut]
  where
    asked = [h | ("--hash", h) <- zip args (drop 1 args)]
    known = Map.fromList [(T.unpack $ renderProgramHash p.hash, p) | p <- run.programs]
    body
        | "--all" `elem` args = map MsgProgram run.programs
        | otherwise = [maybe (MsgMissing $ hashOf $ T.pack h) MsgProgram $ Map.lookup h known | h <- asked]


sha :: Char -> Sha
sha c = either (error . T.unpack) id $ mkSha $ T.replicate 40 $ T.singleton c


hashOf :: Text -> ProgramHash
hashOf = either (error . T.unpack) id . mkProgramHash


owner :: Settings
owner = resolveSettings noOverrides


exampleHello :: Maybe Natural -> Hello
exampleHello budget = Hello {limits = StageLimits 128 256 4096, loopBudget = budget, countedLoops = True, settings = owner}


-- | A program: its hash, stage, a chain of nested loops by their caps,
-- and the size of its translation (its digest follows from the size), or
-- why it does not translate.
fakeProgram :: Text -> Stage -> [Natural] -> Either Text Natural -> ProgramInfo
fakeProgram h stage caps translated =
    ProgramInfo
        { hash = hashOf h
        , names = ["family:" <> h]
        , stage
        , replaced = Nothing
        , rules = []
        , loops =
            Right
                Loops
                    { each = zipWith3 loopAt [0 ..] caps chains
                    , worstCase = Count (if null caps then 0 else product caps) False
                    , allLoops = Count (sum chains) False
                    , budgeted = Nothing
                    }
        , translation = (\n -> Translation (T.justifyLeft 64 '0' $ T.pack $ show n) n) <$> translated
        }
  where
    chains = scanl1 (*) caps
    loopAt depth c chain =
        LoopFact
            { header = 10 + depth
            , offset = 0x100 * (depth + 1)
            , cap = c
            , cappedBy = ByLimit
            , depth
            , parent = if depth == 0 then Nothing else Just (9 + depth)
            , blocks = 2
            , chain = Count chain False
            }


-- | Two commits, @base@ and @head@, and a 32-thread hybrid machine.
fakeWorld :: GameState -> FakeAdapter
fakeWorld game =
    FakeAdapter
        { revisions = Map.fromList [("head", sha 'a'), ("base", sha 'b')]
        , builds = Map.empty
        , runs =
            Map.fromList
                [ (sha 'a', FakeRun (exampleHello $ Just 65536) [p1, p2 {translation = Right $ Translation (T.replicate 64 "9") 999}, p3] 3 False)
                , (sha 'b', FakeRun (exampleHello Nothing) [p1, p2, p3 {translation = Right $ Translation (T.replicate 64 "7") 70}] 3 False)
                ]
        , game
        , cpus = Cpus {online = cpuSet "0-31", efficient = Just $ cpuSet "16-31"}
        }
  where
    p1 = fakeProgram "1111111111111111" Compute [4096, 4096] (Right 100)
    p2 = fakeProgram "2222222222222222" Compute [4096] (Right 200)
    p3 = fakeProgram "3333333333333333" Pixel [] (Left "unsupported at 0x10: a thing")
    cpuSet = either (error . T.unpack) id . parseCpuSet


input :: Selection -> Maybe Text -> InfoInput
input = inputAt "head"


inputAt :: Text -> Selection -> Maybe Text -> InfoInput
inputAt revision selection base =
    InfoInput {revision, base, selection, settings = owner, cores = AutoCores, shaders = "/title/shaders.rpf"}


some :: [Text] -> Selection
some (h : hs) = Programs $ hashOf h :| map hashOf hs
some [] = error "no hashes"


tests :: TestTree
tests =
    testGroup
        "Shader.Info"
        [ testCase "hashes: in the order asked, each once; one in no container is missing (exit 3)" $ do
            let (result, _) = runFakes (fakeWorld GameIdle) $ shaderInfo $ input (some ["2222222222222222", "1111111111111111", "2222222222222222", "4444444444444444"]) Nothing
            report <- assertRight result
            map (renderProgramHash . (.program.hash)) report.programs @?= ["2222222222222222", "1111111111111111"]
            map renderProgramHash report.missing @?= ["4444444444444444"]
            reportExitCode report @?= 3
            -- positive control: all found, exit 0
            let (found, _) = runFakes (fakeWorld GameIdle) $ shaderInfo $ input (some ["1111111111111111"]) Nothing
            (reportExitCode <$> found) @?= Right 0
        , testCase "the game running: built and run on the efficiency cores at nice 19" $ do
            let (result, calls) = runFakes (fakeWorld GameRuns) $ shaderInfo $ input (some ["1111111111111111"]) Nothing
            report <- assertRight result
            let eCores = report.placement
            eCores.niceness @?= Just 19
            eCores.jobs @?= 16
            eCores.why @?= ForTheGame
            [p | Built _ p <- calls] @?= [eCores]
            [p | Ran _ p _ <- calls] @?= [eCores]
            -- and the threads asked of the adapter are the cores taken
            [take 2 (drop 4 args) | Ran _ _ args <- calls] @?= [["--jobs", "16"]]
            -- positive control: idle, every core
            let (idle, idleCalls) = runFakes (fakeWorld GameIdle) $ shaderInfo $ input (some ["1111111111111111"]) Nothing
            ((.placement.jobs) <$> idle) @?= Right 32
            [p.niceness | Built _ p <- idleCalls] @?= [Nothing]
        , testCase "with a base: each program compared, both revisions built and run" $ do
            let (result, calls) = runFakes (fakeWorld GameIdle) $ shaderInfo $ input AllPrograms (Just "base")
            report <- assertRight result
            [(renderProgramHash pr.program.hash, fst <$> pr.against) | pr <- report.programs]
                @?= [ ("1111111111111111", Just Unchanged)
                    , ("2222222222222222", Just Changed)
                    , ("3333333333333333", Just NowFails)
                    ]
            report.everything @?= True
            [r | Resolved r <- calls] @?= ["head", "base"]
            [c | Built c _ <- calls] @?= [sha 'a', sha 'b']
            [c | Ran c _ _ <- calls] @?= [sha 'a', sha 'b']
            ((.revision.asked) <$> report.base) @?= Just "base"
        , testCase "settings the translator did not take stop the run (RED guard)" $ do
            let other = owner {loopExit = True}
                took = Hello (StageLimits 128 256 4096) Nothing True other
                world = (fakeWorld GameIdle) {runs = Map.adjust (\r -> FakeRun took r.programs r.containers r.cut) (sha 'a') (fakeWorld GameIdle).runs}
                (result, _) = runFakes world $ shaderInfo $ input (some ["1111111111111111"]) Nothing
            result @?= Left (SettingsNotTaken (revisionOf "head" 'a') owner other)
        , testCase "an unknown revision: nothing built or run" $ do
            let (result, calls) = runFakes (fakeWorld GameIdle) $ shaderInfo $ inputAt "nope" (some ["1111111111111111"]) Nothing
            case result of
                Left (RevisionUnknown "nope" _) -> pure ()
                other -> assertFailure $ show other
            [() | Built _ _ <- calls] @?= []
        , testCase "a base that does not build: nothing run" $ do
            let world = (fakeWorld GameIdle) {builds = Map.singleton (sha 'b') (BuildFailed "error[E0425]")}
                (result, calls) = runFakes world $ shaderInfo $ input (some ["1111111111111111"]) (Just "base")
            result @?= Left (NotBuilt (revisionOf "base" 'b') (BuildFailed "error[E0425]"))
            [() | Ran {} <- calls] @?= []
        , testCase "an adapter that stops before done is not taken as an answer" $ do
            let world = (fakeWorld GameIdle) {runs = Map.adjust (\r -> r {cut = True}) (sha 'a') (fakeWorld GameIdle).runs}
                (result, _) = runFakes world $ shaderInfo $ input (some ["1111111111111111"]) Nothing
            result @?= Left (UnreadableRun (revisionOf "head" 'a') NoDone)
        , testCase "the adapter's arguments: file, replacements, jobs, each hash once, every setting" $
            adapterArgs "/s.rpf" (Prepared (sha 'a') "/x" "/r.txt" False) (Placement Nothing Nothing 8 NoGame) (some ["1111111111111111", "1111111111111111"]) (Settings Wave64 Amd False False True True)
                @?= [ "--shaders"
                    , "/s.rpf"
                    , "--replacements"
                    , "/r.txt"
                    , "--jobs"
                    , "8"
                    , "--hash"
                    , "1111111111111111"
                    , "--wave"
                    , "64"
                    , "--vendor"
                    , "amd"
                    , "--single-return"
                    , "off"
                    , "--point-loads"
                    , "off"
                    , "--loop-exit"
                    , "on"
                    , "--join-edges"
                    , "on"
                    ]
        , testCase "comparing translations" $ do
            let t n = Right $ Translation "d" n
            compareTranslations (t 1) (t 1) @?= Unchanged
            compareTranslations (t 1) (t 2) @?= Changed
            compareTranslations (t 1) (Left "x") @?= NowFails
            compareTranslations (Left "x") (t 1) @?= NowTranslates
            compareTranslations (Left "x") (Left "y") @?= FailsInBoth
        ]
  where
    revisionOf asked c = Revision asked (sha c)
