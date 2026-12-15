{- | @log removal@ end to end: the synthetic play log (larp's formats,
invented values, @test/fixtures/playlog-removal.log@) read through the
real file interpreter and rendered, against its golden report; the
report's width and alphabet; the JSON's shape; the exits; and the line
fold of the real and the fake 'Files' alike.
-}
module LarpTools.PlayLogTest
    ( tests
    ) where

import Data.Aeson (Value (..))
import Data.ByteString (ByteString)
import Data.Char (isAscii, isPrint)
import Data.Foldable (toList)
import Effectful (runEff, runPureEff)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as Vector

import LarpTools.Assert (assertContains)
import LarpTools.Colour (Colouring (..), PaletteColour (..), paint)
import LarpTools.ColourAssert (assertColoured, assertNoEscape, assertUncoloured)
import LarpTools.Fake (World (..), emptyWorld, runFake, runFilesFake)
import LarpTools.Files (foldLines, runFilesIO)
import LarpTools.PlayLog (LogRemovalError (..), RemovalInput (..), describeLogRemovalError, findRemovals, removalExitCode, removalsJson)
import LarpTools.PlayLog.Render (renderRemovals, width)
import LarpTools.Styled (plainText)


tests :: TestTree
tests =
    testGroup
        "PlayLog (log removal)"
        [ testCase "the synthetic log's report, line for line" $ do
            removals <- found fixture
            want <- TE.decodeUtf8 <$> BS.readFile "test/fixtures/playlog-removal.txt"
            same (plainText $ renderRemovals removals) want
        , testCase "every line fits 80 columns, printable ASCII only" $ do
            text <- plainText . renderRemovals <$> found fixture
            case [l | l <- T.lines text, T.length l > width || T.any (\c -> not (isAscii c && isPrint c)) l] of
                [] -> pure ()
                bad -> assertFailure $ "too wide or not ASCII: " <> show bad
        , testCase "the JSON: one removal, the stuck flight marked, the failure counted once" $ do
            removals <- found fixture
            let json = removalsJson fixture $ NE.fromList removals
                removal = at "removals" json >>= firstOf
            ((removal >>= at "flights" >>= firstOf) >>= at "standing") @?= Just (String "stuck")
            (removal >>= at "failure" >>= at "copies") @?= Just (Number 2)
            (removal >>= at "stuck" >>= at "number") @?= Just (Number 501)
        , testCase "coloured: the stuck submission magenta, its label and its marker; the words the same" $ do
            report <- renderRemovals <$> found fixture
            assertColoured Magenta "<- stuck" report
            assertColoured Magenta "stuck:" report
            assertUncoloured "removal" report
        , testCase "the JSON: never an escape, though the report painted has them (positive control)" $ do
            removals <- found fixture
            assertContains "\ESC[35m" $ paint Coloured $ renderRemovals removals
            assertNoEscape $ T.pack $ LBC.unpack $ Aeson.encode $ removalsJson fixture $ NE.fromList removals
        , testCase "a log without a removal: exit 3, said so" $
            withSystemTempDirectory "playlog" $ \dir -> do
                let path = dir </> "play.log"
                BS.writeFile path "2026-01-02T03:04:05.000000Z  INFO larp::hooks: hook: installed title fence wait\n"
                result <- runEff $ runFilesIO $ findRemovals RemovalInput {playLog = path, before = 30}
                case result of
                    Left e -> do
                        e @?= NoRemoval path
                        removalExitCode e @?= 3
                        assertContains "no device removal found" $ describeLogRemovalError e
                    Right _ -> assertFailure "expected no removal"
        , testCase "a log that cannot be read: exit 1" $ do
            result <- runEff $ runFilesIO $ findRemovals RemovalInput {playLog = "test/fixtures/no-such.log", before = 30}
            case result of
                Left e@(LogUnreadable _) -> removalExitCode e @?= 1
                other -> assertFailure $ "expected LogUnreadable, got " <> show (fmap length other)
        , testCase "the real and the fake fold read the same lines" $
            withSystemTempDirectory "playlog" $ \dir ->
                mapM_ (sameLines dir) ["", "\n", "a", "a\n", "a\n\nb\r\nc", "\ESC[2mx\ESC[0m\n" <> BS.replicate 70000 0x41 <> "\nz\n"]
        ]
  where
    fixture = "test/fixtures/playlog-removal.log"
    found path =
        runEff (runFilesIO $ findRemovals RemovalInput {playLog = path, before = 30}) >>= \case
            Right removals -> pure $ toList removals
            Left e -> assertFailure $ T.unpack $ describeLogRemovalError e
    at key = \case
        Object o -> KeyMap.lookup key o
        _ -> Nothing
    firstOf = \case
        Array a -> a Vector.!? 0
        _ -> Nothing
    -- The first line that differs, then the whole comparison.
    same got want = do
        case [(n, g, w) | (n, g, w) <- zip3 [1 :: Int ..] (T.lines got <> repeat "<end>") (T.lines want), g /= w] of
            (n, g, w) : _ -> assertFailure $ "line " <> show n <> ":\n  got:  " <> show g <> "\n  want: " <> show w
            [] -> pure ()
        got @?= want


-- | One file's lines through both interpreters.
sameLines :: FilePath -> ByteString -> IO ()
sameLines dir bytes = do
    let path = dir </> "lines"
    BS.writeFile path bytes
    real <- runEff $ runFilesIO $ foldLines path (flip (:)) []
    let (fake, _, _) = runPureEff $ runFake emptyWorld {files = Map.singleton path bytes} $ runFilesFake $ foldLines path (flip (:)) []
    real @?= fake
    fmap reverse real @?= Right (withoutLastEmpty $ BS.split 10 bytes)
  where
    -- A final newline ends the last line; it starts none.
    withoutLastEmpty parts = case reverse parts of
        "" : rest -> reverse rest
        _ -> parts
