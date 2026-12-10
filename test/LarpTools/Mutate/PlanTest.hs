{- | Mutation plans: a whole plan read into its types, the defaults, every
refusal by the place it names (each beside the valid plan it differs
from), and a mutant applied to a file's bytes or refused.
-}
module LarpTools.Mutate.PlanTest
    ( tests
    , examplePlan
    , planOf
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Hedgehog (forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Mutate.Plan
    ( Argv (..)
    , Expect (..)
    , Mutant (..)
    , Plan (..)
    , Refusal (..)
    , TestName (..)
    , applyMutant
    , describeRefusal
    , mkMutantId
    , mkSourcePath
    , namedTestArgv
    , occurrences
    , parsePlan
    , planFolder
    , renderArgv
    , renderMutantId
    , sourcePath
    )


-- | A plan with every key.
examplePlan :: Text
examplePlan =
    T.unlines
        [ "folder = \"../..\""
        , "setup = [[\"hpack\"], [\"sh\", \"-c\", \"true\"]]"
        , "build = [\"cabal\", \"build\", \"--enable-tests\"]"
        , "test = [\"cabal\", \"test\"]"
        , "test-one = [\"cabal\", \"test\", \"--test-option=-p\", \"--test-option={test}\"]"
        , ""
        , "[[mutant]]"
        , "id = \"M1\""
        , "file = \"src/LarpTools/Cpu.hs\""
        , "from = \"GameRuns -> efficiency ForTheGame\""
        , "to = \"GameRuns -> everything ForTheGame\""
        , ""
        , "[[mutant]]"
        , "id = \"M2.nice_\""
        , "file = \"./src//LarpTools/Cpu.hs\""
        , "from = \"\"\"\nline one\nline two\"\"\""
        , "to = \"\""
        , "expect = { test = \"the command: nice\" }"
        ]


-- | A plan's text with one line replaced (by its start) or added.
planOf :: [(Text, Maybe Text)] -> Text
planOf changes = T.unlines $ foldl change (T.lines minimal) changes
  where
    change ls (start, new) = case break (start `T.isPrefixOf`) ls of
        (before, _ : after) -> before <> maybe [] pure new <> after
        (before, []) -> before <> maybe [] pure new
    minimal =
        T.unlines
            [ "folder = \".\""
            , "test = [\"sh\", \"test.sh\"]"
            , "[[mutant]]"
            , "id = \"A\""
            , "file = \"lib.sh\""
            , "from = \"x + y\""
            , "to = \"x - y\""
            ]


refusedWith :: String -> Text -> [(Text, Maybe Text)] -> TestTree
refusedWith name fragment changes = testCase name $ do
    problems <- assertLeft $ parsePlan $ planOf changes
    assertContains fragment $ T.unlines problems


tests :: TestTree
tests =
    testGroup
        "Mutate.Plan"
        [ testCase "every key read into its type" $ do
            plan <- assertRight $ parsePlan examplePlan
            plan.folder @?= "../.."
            plan.setup @?= [Argv "hpack" [], Argv "sh" ["-c", "true"]]
            plan.build @?= Just (Argv "cabal" ["build", "--enable-tests"])
            plan.test @?= Argv "cabal" ["test"]
            fmap (`namedTestArgv` TestName "a b") plan.testOne @?= Just (Argv "cabal" ["test", "--test-option=-p", "--test-option=a b"])
            case plan.mutants of
                m1 :| [m2] -> do
                    renderMutantId m1.mutantId @?= "M1"
                    sourcePath m1.file @?= "src/LarpTools/Cpu.hs"
                    m1.expect @?= ExpectKilled
                    renderMutantId m2.mutantId @?= "M2.nice_"
                    sourcePath m2.file @?= "src/LarpTools/Cpu.hs"
                    m2.from @?= "line one\nline two"
                    m2.to @?= ""
                    m2.expect @?= ExpectTestFails (TestName "the command: nice")
                other -> assertFailure $ "two mutants, not " <> show (length other)
        , testCase "the minimal plan: no setup, no build, killed expected" $ do
            plan <- assertRight $ parsePlan $ planOf []
            plan.setup @?= []
            plan.build @?= Nothing
            plan.testOne @?= Nothing
            (.expect) <$> plan.mutants @?= ExpectKilled :| []
        , testCase "the folder is from the plan file's folder; an absolute one stands" $ do
            plan <- assertRight $ parsePlan examplePlan
            planFolder "/r/test/mutants/cpu.toml" plan @?= "/r/test/mutants/../.."
            absolute <- assertRight $ parsePlan $ planOf [("folder", Just "folder = \"/abs/x\"")]
            planFolder "/r/p.toml" absolute @?= "/abs/x"
        , testGroup
            "refused, naming the place"
            [ refusedWith "an unknown key" "tset" [("folder", Just "folder = \".\"\ntset = [\"sh\"]")]
            , refusedWith "an unknown key in a mutant" "frm" [("to", Just "to = \"x - y\"\nfrm = \"x\"")]
            , refusedWith "no test" "test" [("test", Nothing)]
            , refusedWith "no folder" "folder" [("folder", Nothing)]
            , refusedWith "an empty test argv" "give a program" [("test", Just "test = []")]
            , refusedWith "a test argv whose program is empty" "give a program" [("test", Just "test = [\"\", \"x\"]")]
            , refusedWith "a setup argv that is not a list" "setup" [("test", Just "test = [\"sh\"]\nsetup = [\"hpack\"]")]
            , refusedWith "no mutant" "mutant" [("[[mutant]]", Nothing), ("id", Nothing), ("file", Nothing), ("from", Nothing), ("to", Nothing)]
            , refusedWith "an id with a space" "may hold only" [("id", Just "id = \"A B\"")]
            , refusedWith "an id past 24 characters" "longer than 24" [("id", Just "id = \"abcdefghijklmnopqrstuvwxyz\"")]
            , refusedWith "an absolute file" "is absolute" [("file", Just "file = \"/etc/passwd\"")]
            , refusedWith "a file that climbs out" "'..'" [("file", Just "file = \"src/../../x\"")]
            , refusedWith "an empty from" "from: must not be empty" [("from", Just "from = \"\"")]
            , refusedWith "a to that changes nothing" "changes nothing" [("to", Just "to = \"x + y\"")]
            , refusedWith "an expect that is neither" "\"killed\" or { test" [("to", Just "to = \"x\"\nexpect = \"dead\"")]
            , refusedWith "an expected test without test-one" "no test-one" [("to", Just "to = \"x\"\nexpect = { test = \"t\" }")]
            , refusedWith "a test-one without {test}" "put {test}" [("test", Just "test = [\"sh\"]\ntest-one = [\"sh\", \"t.sh\"]")]
            , testCase "two mutants with one id, the id named" $ do
                problems <- assertLeft $ parsePlan $ planOf [] <> T.unlines ["[[mutant]]", "id = \"A\"", "file = \"b.sh\"", "from = \"1\"", "to = \"2\""]
                assertContains "the id A" $ T.unlines problems
            , testCase "positive controls: the same plans, valid" $ do
                _ <- assertRight $ parsePlan $ planOf [("to", Just "to = \"x\"\nexpect = \"killed\"")]
                _ <- assertRight $ parsePlan $ planOf [("to", Just "to = \"x\"\nexpect = { test = \"t\" }"), ("test", Just "test = [\"sh\"]\ntest-one = [\"sh\", \"t.sh\", \"{test}\"]")]
                _ <- assertRight $ parsePlan $ planOf [] <> T.unlines ["[[mutant]]", "id = \"B\"", "file = \"b.sh\"", "from = \"1\"", "to = \"2\""]
                _ <- assertRight $ parsePlan $ planOf [("id", Just "id = \"abcdefghijklmnopqrstuvwx\"")]
                pure ()
            ]
        , testGroup
            "applying a mutant"
            [ testCase "from once: replaced, every other byte kept (CRLF too)" $
                applyMutant (mutant "x + y" "x - y") (Just "a\r\nz = x + y\r\nb x\r\n") @?= Right "a\r\nz = x - y\r\nb x\r\n"
            , testCase "from absent: refused with the count 0" $
                applyMutant (mutant "x + y" "x - y") (Just "x+y\n") @?= Left (FromCount 0)
            , testCase "from twice: refused with the count 2" $
                applyMutant (mutant "x + y" "x - y") (Just "x + y\nx + y\n") @?= Left (FromCount 2)
            , testCase "overlaps count: aa is twice in aaa, once in aab" $ do
                applyMutant (mutant "aa" "b") (Just "aaa") @?= Left (FromCount 2)
                applyMutant (mutant "aa" "b") (Just "aab") @?= Right "bb"
                occurrences "aa" "aaaa" @?= 3
            , testCase "no file, and a file that is not UTF-8" $ do
                applyMutant (mutant "x" "y") Nothing @?= Left FileMissing
                applyMutant (mutant "x" "y") (Just $ BS.pack [0x78, 0xff, 0xfe]) @?= Left NotText
            , testCase "a refusal names the mutant, the file, the count and the next step" $ do
                let said = describeRefusal (mutant "x" "y") (FromCount 3)
                assertContains "mutant A" said
                assertContains "lib.sh" said
                assertContains "3 times" said
                assertContains "add the lines around it" said
                assertContains "copy it from the file exactly" $ describeRefusal (mutant "x" "y") (FromCount 0)
            , testProperty "a from that occurs once becomes to, and nothing else changes" $ property $ do
                before <- forAll $ Gen.text (Range.linear 0 40) (Gen.element ("ab \n" :: String))
                after <- forAll $ Gen.text (Range.linear 0 40) (Gen.element ("ab \n" :: String))
                from <- forAll $ ("#" <>) <$> Gen.text (Range.linear 0 6) (Gen.element ("xyz" :: String))
                to <- forAll $ Gen.text (Range.linear 0 6) (Gen.element ("cd\n" :: String))
                let m = (mutant from to) {to}
                applyMutant m (Just $ TE.encodeUtf8 $ before <> from <> after) === Right (TE.encodeUtf8 $ before <> to <> after)
            , testCase "argv as a person types it" $
                renderArgv (Argv "sh" ["-c", "a b", ""]) @?= "sh -c 'a b' ''"
            ]
        ]
  where
    mutant from to =
        Mutant
            { mutantId = either (error . T.unpack) id $ mkMutantId "A"
            , file = either (error . T.unpack) id $ mkSourcePath "lib.sh"
            , from
            , to
            , expect = ExpectKilled
            }
