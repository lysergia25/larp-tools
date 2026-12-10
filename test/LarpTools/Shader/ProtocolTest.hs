{- | The adapter's lines: the fixture the Rust side prints
(@rust/ab-protocol/fixtures/shader-info.jsonl@) read and written back,
every kind of line in it, and each refusal beside a line that reads: an
unknown field or type, a missing field, a bad hash, another version, and
runs that stop early, say hello twice or count otherwise.
-}
module LarpTools.Shader.ProtocolTest
    ( tests
    ) where

import Control.Monad (void)
import Data.Aeson (Value)
import Data.ByteString (ByteString)
import Data.List (nub, sort)
import Hedgehog (forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Shader.Protocol
    ( AdapterRun (..)
    , Message (..)
    , ProgramInfo (..)
    , ProtocolError (..)
    , decodeMessage
    , decodeRun
    , encodeMessage
    , messageKind
    , mkProgramHash
    , renderProgramHash
    )


fixture :: IO [ByteString]
fixture = BC.lines <$> BS.readFile "rust/ab-protocol/fixtures/shader-info.jsonl"


tests :: TestTree
tests =
    testGroup
        "Shader.Protocol"
        [ testCase "every fixture line reads, and writes back to the same JSON" $ do
            lines' <- fixture
            length lines' @?= 7
            mapM_ roundTrip lines'
        , testCase "the fixture has every kind of line" $ do
            kinds <- mapM (fmap messageKind . assertRight . decodeMessage) =<< fixture
            nub (sort kinds) @?= [minBound .. maxBound]
        , testCase "a run: hello, programs and missing in order, done" $ do
            [hello, _, p1, p2, p3, missing, _] <- fixture
            run <- assertRight $ decodeRun [hello, p1, missing, p2, p3, done 3 25731]
            map (renderProgramHash . (.hash)) run.programs @?= ["00112233aabbccdd", "ffeeddccbbaa9988", "0123456789abcdef"]
            map renderProgramHash run.missing @?= ["fedcba9876543210"]
            run.containers @?= 25731
            -- carriage returns (a Windows build's) and blank lines are not the run's
            crlf <- assertRight $ decodeRun $ map (<> "\r") [hello, p1, done 1 1] <> [""]
            length crlf.programs @?= 1
        , testCase "a field the reader does not know is refused, by name" $ do
            [_, _, p1, _, _, _, _] <- fixture
            void (assertRight (decodeMessage p1))
            e <- assertLeft $ decodeMessage $ insertField "colour" p1
            assertContains "unknown field colour" e
            loopExtra <- assertLeft $ decodeMessage $ replace "\"blocks\":9," "\"blocks\":9,\"spare\":1," p1
            assertContains "spare" loopExtra
        , testCase "a missing field, an unknown type and a bad value are refused" $ do
            [hello, _, p1, _, _, _, _] <- fixture
            assertContains "names" =<< assertLeft (decodeMessage $ replace "\"names\":[\"CS_Example_Gather\",\"CS_Example_Gather_Copy\"]," "" p1)
            assertContains "unknown type" =<< assertLeft (decodeMessage "{\"type\":\"goodbye\"}")
            assertContains "stage" =<< assertLeft (decodeMessage $ replace "\"stage\":\"compute\"" "\"stage\":\"hull\"" p1)
            assertContains "hash" =<< assertLeft (decodeMessage $ replace "00112233aabbccdd" "00112233" p1)
            assertContains "capped_by" =<< assertLeft (decodeMessage $ replace "\"capped_by\":\"limit\"" "\"capped_by\":\"guess\"" p1)
            assertContains "ok or error" =<< assertLeft (decodeMessage $ replace "{\"error\":\"no DXIL part\"}" "{}" (BC.pack "{\"type\":\"program\",\"hash\":\"0123456789abcdef\",\"names\":[],\"stage\":\"none\",\"replaced\":null,\"rules\":[],\"loops\":{\"error\":\"no DXIL part\"},\"translation\":{\"error\":\"no DXIL part\"}}"))
            assertContains "vendor" =<< assertLeft (decodeMessage $ replace "\"nvidia\"" "\"intel\"" hello)
            assertContains "another adapter" =<< assertLeft (decodeMessage $ replace "\"shader-info\"" "\"translate-native\"" hello)
        , testCase "a run must start with hello in this version and end with done" $ do
            [hello, _, p1, _, _, _, _] <- fixture
            _ <- assertRight $ decodeRun [hello, p1, done 1 9]
            decodeRun [] @?= Left NoLines
            decodeRun [p1, done 1 9] @?= Left NoHello
            decodeRun [replace "\"protocol\":1" "\"protocol\":2" hello, p1, done 1 9] @?= Left (OtherVersion 2)
            decodeRun [hello, p1] @?= Left NoDone
            decodeRun [hello, p1, hello, done 1 9] @?= Left (HelloAgain 3)
            decodeRun [hello, done 0 9, p1] @?= Left (AfterDone 3)
            decodeRun [hello, p1, done 2 9] @?= Left (CountsDiffer 2 1)
            assertLeft (decodeRun [hello, "{not json", done 0 9]) >>= \case
                BadLine 2 _ -> pure ()
                other -> fail $ show other
        , testProperty "hashes: 16 hex digits, read in either case, written lower" $ property $ do
            digits <- forAll $ Gen.text (Range.singleton 16) $ Gen.element ("0123456789abcdefABCDEF" :: String)
            (renderProgramHash <$> mkProgramHash digits) === Right (T.toLower digits)
            short <- forAll $ Gen.text (Range.linear 0 15) Gen.hexit
            either (const True) (const False) (mkProgramHash short) === True
        ]
  where
    done :: Int -> Int -> ByteString
    done n c = BC.pack $ "{\"type\":\"done\",\"programs\":" <> show n <> ",\"containers\":" <> show c <> "}"


-- | The line read and written back is the same JSON value.
roundTrip :: ByteString -> IO ()
roundTrip line = do
    message <- assertRight $ decodeMessage line
    let again = encodeMessage message
    (Aeson.decodeStrict again :: Maybe Value) @?= Aeson.decodeStrict line
    decodeMessage again @?= Right message
    case message of
        MsgHello v _ -> v @?= 1
        _ -> pure ()


-- | A line with one more top-level field.
insertField :: T.Text -> ByteString -> ByteString
insertField name line = BC.pack ("{\"" <> T.unpack name <> "\":1,") <> BS.drop 1 line


replace :: T.Text -> T.Text -> ByteString -> ByteString
replace from to = TE.encodeUtf8 . T.replace from to . TE.decodeUtf8
