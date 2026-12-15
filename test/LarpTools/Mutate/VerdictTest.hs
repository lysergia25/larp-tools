{- | What @mutate@ decides, without fakes: a mutant's verdict from its
steps, the baseline's, the steps a copy runs, the defaults, and the exit
code as a function of the verdicts alone; and the output: at most 80
columns of printable ASCII, the bad verdicts said apart.
-}
module LarpTools.Mutate.VerdictTest
    ( tests
    , mutantNamed
    ) where

import Data.Char (isAscii, isPrint)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Hedgehog (Gen, assert, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertNotContains, assertRight)
import LarpTools.Colour (Colouring (..), PaletteColour (..), paint)
import LarpTools.ColourAssert (assertColoured, assertNoEscape, assertUncoloured)
import LarpTools.Cpu (Placement (..), Why (..))
import LarpTools.Cpu.CoreChoice (parseCpuSet)
import LarpTools.Mutate.Plan
    ( Argv (..)
    , Expect (..)
    , Mutant (..)
    , Plan (..)
    , Refusal (..)
    , TestName (..)
    , mkMutantId
    , mkSourcePath
    , parsePlan
    )
import LarpTools.Mutate.Render (mutateOutcomeJson, renderMutateOutcome)
import LarpTools.Mutate.Verdict
    ( Baseline (..)
    , MutantResult (..)
    , Outcome (..)
    , Report (..)
    , Step (..)
    , StepExit (..)
    , StepKind (..)
    , StepRecord (..)
    , StepResult (..)
    , Verdict (..)
    , classify
    , copySteps
    , defaultJobs
    , defaultTimeout
    , judgeBaseline
    , outcomeExitCode
    , remaining
    , verdictsExitCode
    )
import LarpTools.Styled (plainText)


-- | A mutant by id, of @lib.sh@.
mutantNamed :: Text -> Expect -> Mutant
mutantNamed name expect =
    Mutant
        { mutantId = either (error . T.unpack) id $ mkMutantId name
        , file = either (error . T.unpack) id $ mkSourcePath "lib.sh"
        , from = "x + y"
        , to = "x - y"
        , expect
        }


record :: StepKind -> StepExit -> Double -> StepRecord
record kind exit seconds = StepRecord {step = Step kind (Argv "x" []), result = StepResult {exit, seconds, outputTail = ["out"], logFile = "/w/logs/x.log"}}


-- | The record with this output.
withTail :: [Text] -> StepRecord -> StepRecord
withTail lines' r = r {result = r.result {outputTail = lines'}}


pass, failed :: StepKind -> StepRecord
pass kind = record kind (Exited 0) 1
failed kind = record kind (Exited 1) 1


plan :: Plan
plan =
    Plan
        { folder = "."
        , setup = [Argv "setup" []]
        , build = Just $ Argv "build" []
        , test = Argv "test" []
        , testOne = Nothing
        , mutants = mutantNamed "A" ExpectKilled :| []
        }


somePlacement :: Placement
somePlacement = Placement {cpus = Just $ either (error . T.unpack) id $ parseCpuSet "16-31", niceness = Just 19, jobs = 16, why = ForTheGame}


verdicts :: Gen Verdict
verdicts =
    Gen.choice
        [ pure Killed
        , pure Survived
        , pure NoCompile
        , StepTimedOut <$> Gen.element [BuildStep, TestStep, SetupStep]
        , Refused . FromCount <$> Gen.int (Range.linear 0 4)
        , Broken <$> Gen.text (Range.linear 0 120) Gen.unicode
        ]


report :: [MutantResult] -> Report
report results =
    Report
        { folder = "/home/someone/a/rather/long/folder/name/that/goes/past/the/edge/of/the/terminal/x"
        , gitCopies = True
        , placement = somePlacement
        , jobs = 4
        , timeout = 600
        , baselineSeconds = 42.4
        , hasBuild = False
        , results
        , kept = Just "/tmp/w"
        }


tests :: TestTree
tests =
    testGroup
        "Mutate.Verdict"
        [ testCase "a test failing is a kill; every step passing a survivor" $ do
            classify [pass SetupStep, pass BuildStep, failed TestStep] @?= Killed
            classify [pass BuildStep, failed (NamedTestStep $ TestName "t")] @?= Killed
            classify [pass SetupStep, pass BuildStep, pass TestStep] @?= Survived
        , testCase "the build failing is no compile, never a kill" $
            classify [pass SetupStep, failed BuildStep] @?= NoCompile
        , testCase "a timeout names its step; setup failing or a program missing is broken" $ do
            classify [pass BuildStep, record TestStep TimedOut 600] @?= StepTimedOut TestStep
            classify [record BuildStep TimedOut 600] @?= StepTimedOut BuildStep
            case classify [failed SetupStep] of
                Broken why -> assertContains "setup x exited 1" why
                other -> fail $ show other
            case classify [record TestStep (CouldNotStart "no such file") 0] of
                Broken why -> assertContains "no such file" why
                other -> fail $ show other
        , testCase "the baseline: every step passes, its time the total" $ do
            judgeBaseline [pass BuildStep, pass TestStep] @?= BaselinePassed 2
            judgeBaseline [pass BuildStep, failed TestStep, pass TestStep] @?= BaselineFailed (failed TestStep)
        , testCase "steps: setup, build, test; a named test alone for a mutant that expects it" $ do
            p <-
                assertRight $
                    parsePlan $
                        T.unlines
                            [ "folder = \".\""
                            , "setup = [[\"setup\"]]"
                            , "build = [\"build\"]"
                            , "test = [\"test\"]"
                            , "test-one = [\"one\", \"{test}\"]"
                            , "[[mutant]]\nid = \"A\"\nfile = \"f\"\nfrom = \"1\"\nto = \"2\"\nexpect = { test = \"t1\" }"
                            , "[[mutant]]\nid = \"B\"\nfile = \"f\"\nfrom = \"1\"\nto = \"2\""
                            , "[[mutant]]\nid = \"C\"\nfile = \"f\"\nfrom = \"1\"\nto = \"3\"\nexpect = { test = \"t1\" }"
                            ]
            case p.mutants of
                a :| [b, _] -> do
                    -- the baseline: each named test once, after the test command
                    map (.kind) (copySteps p Nothing) @?= [SetupStep, BuildStep, TestStep, NamedTestStep (TestName "t1")]
                    map (.argv) (drop 3 $ copySteps p Nothing) @?= [Argv "one" ["t1"]]
                    map (.kind) (copySteps p (Just a)) @?= [SetupStep, BuildStep, NamedTestStep (TestName "t1")]
                    map (.kind) (copySteps p (Just b)) @?= [SetupStep, BuildStep, TestStep]
                other -> fail $ show other
            map (.kind) (copySteps plan {setup = [], build = Nothing} Nothing) @?= [TestStep]
        , testCase "the time a limit leaves" $
            remaining 10 [pass BuildStep, record TestStep (Exited 0) 2.5] @?= 6.5
        , testCase "defaults: ten times the baseline and a minute; a quarter of the CPUs, 1 to the mutants" $ do
            defaultTimeout 3 @?= 90
            defaultTimeout 0.01 @?= 61
            defaultJobs somePlacement 10 @?= 4
            defaultJobs somePlacement 2 @?= 2
            defaultJobs (Placement Nothing Nothing 2 NoGame) 10 @?= 1
        , testCase "exit codes: 0 all killed, 1 any other, 2 a refusal, 3 the baseline" $ do
            verdictsExitCode [Killed, Killed] @?= 0
            verdictsExitCode [Killed, NoCompile] @?= 1
            verdictsExitCode [Survived] @?= 1
            verdictsExitCode [StepTimedOut TestStep] @?= 1
            verdictsExitCode [Killed, Refused (FromCount 2)] @?= 2
            outcomeExitCode (BaselineBroke Nothing (failed TestStep)) @?= 3
            outcomeExitCode (PlanRefused [(mutantNamed "A" ExpectKilled, FromCount 0)]) @?= 2
            outcomeExitCode (Ran $ report [MutantResult (mutantNamed "A" ExpectKilled) Killed 1 Nothing]) @?= 0
        , testProperty "the exit code is a function of the verdicts: order does not count" $ property $ do
            vs <- forAll $ Gen.list (Range.linear 0 12) verdicts
            shuffled <- forAll $ Gen.shuffle vs
            verdictsExitCode shuffled === verdictsExitCode vs
            verdictsExitCode (Killed : vs) === verdictsExitCode (if null vs then [Killed] else vs)
            assert $ (verdictsExitCode vs == 0) == all (== Killed) vs
        , testProperty "every line of the text is at most 80 columns of printable ASCII" $ property $ do
            vs <- forAll $ Gen.list (Range.linear 1 8) verdicts
            ids <- forAll $ Gen.list (Range.singleton $ length vs) $ Gen.text (Range.linear 1 24) Gen.alphaNum
            tailText <- forAll $ Gen.list (Range.linear 0 4) $ Gen.text (Range.linear 0 200) Gen.unicode
            let results =
                    [ MutantResult (mutantNamed i ExpectKilled) {from = "a\n" <> T.replicate 90 "z"} v 12 (Just $ withTail tailText $ failed TestStep)
                    | (i, v) <- zip ids vs
                    ]
                outcomes = [Ran $ report results, BaselineBroke Nothing (withTail tailText $ failed TestStep)]
            sequence_
                [ do
                    assert $ T.length line <= 80
                    assert $ T.all (\c -> isAscii c && isPrint c) line
                | o <- outcomes
                , line <- T.lines $ plainText $ renderMutateOutcome o
                ]
        , testCase "the text: a table, the bad verdicts said apart with their output, the counts" $ do
            let text =
                    plainText $
                        renderMutateOutcome $
                            Ran $
                                report
                                    [ MutantResult (mutantNamed "M1" ExpectKilled) Killed 40 (Just $ failed TestStep)
                                    , MutantResult (mutantNamed "M2" ExpectKilled) Survived 38 (Just $ pass TestStep)
                                    , MutantResult (mutantNamed "M3" ExpectKilled) NoCompile 12 (Just $ withTail ["error: lib.sh:3"] $ record BuildStep (Exited 1) 12)
                                    ]
            assertContains "M1                        killed          40  lib.sh" text
            assertContains "M2                        SURVIVED" text
            assertContains "M3 NO COMPILE: the build failed, so no test ran" text
            assertContains "  | error: lib.sh:3" text
            assertContains "no build command: a mutant that does not compile counts as killed" text
            assertContains "3 mutants: 1 killed, 1 survived, 1 did not compile, exit 1" text
            assertNotContains "M1 killed:" text
        , testCase "coloured: killed green, SURVIVED and the other bad verdicts red, a failed baseline red" $ do
            let outcome =
                    Ran $
                        report
                            [ MutantResult (mutantNamed "M1" ExpectKilled) Killed 40 (Just $ failed TestStep)
                            , MutantResult (mutantNamed "M2" ExpectKilled) Survived 38 (Just $ pass TestStep)
                            , MutantResult (mutantNamed "M3" ExpectKilled) NoCompile 12 (Just $ record BuildStep (Exited 1) 12)
                            ]
            assertColoured Green "killed" $ renderMutateOutcome outcome
            assertColoured Red "SURVIVED" $ renderMutateOutcome outcome
            assertColoured Red "NO COMPILE" $ renderMutateOutcome outcome
            assertUncoloured "M1" $ renderMutateOutcome $ PlanRefused [(mutantNamed "M1" ExpectKilled, FileMissing)]
            assertColoured Red "FAILED" $ renderMutateOutcome $ BaselineBroke Nothing (failed TestStep)
        , testCase "JSON: never an escape, though the text painted has them (positive control)" $ do
            let outcome = Ran $ report [MutantResult (mutantNamed "M2" ExpectKilled) Survived 38 (Just $ withTail ["\ESC[31mred\ESC[0m"] $ pass TestStep)]
            assertContains "\ESC[" $ paint Coloured $ renderMutateOutcome outcome
            assertNoEscape $ T.pack $ LBC.unpack $ Aeson.encode $ mutateOutcomeJson outcome
        , testCase "the text when the baseline fails: exit 3 and its output" $ do
            let text = plainText $ renderMutateOutcome $ BaselineBroke Nothing (failed TestStep)
            assertContains "baseline FAILED at its test step" text
            assertContains "(exit 3)" text
            assertContains "  | out" text
        , testCase "the text when the plan is refused: every mutant named" $ do
            let text = plainText $ renderMutateOutcome $ PlanRefused [(mutantNamed "A" ExpectKilled, FromCount 2), (mutantNamed "B" ExpectKilled, FileMissing)]
            assertContains "nothing ran (exit 2)" text
            assertContains "mutant A: lib.sh holds the from text 2 times" text
            assertContains "mutant B: lib.sh is not in the folder" text
        , testCase "JSON: the outcome, the exit, each verdict's word" $ do
            let json = mutateOutcomeJson $ Ran $ report [MutantResult (mutantNamed "M3" ExpectKilled) NoCompile 1 Nothing]
            case json of
                Aeson.Object o -> do
                    KeyMap.lookup "outcome" o @?= Just "ran"
                    KeyMap.lookup "exit" o @?= Just (Aeson.Number 1)
                    assertContains "\"verdict\":\"no-compile\"" $ T.pack $ LBC.unpack $ Aeson.encode json
                other -> fail $ show other
        ]
