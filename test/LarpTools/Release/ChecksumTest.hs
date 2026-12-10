{- | Checksum sources and the one way to a 'Verified' file: the parsers
(both checksum-file formats, the notes' lines), the order and agreement of
sources, the judge (as a property against a model), and 'verifyFile' and
'promote' on the fake disk.
-}
module LarpTools.Release.ChecksumTest
    ( tests
    ) where

import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty (..))
import Effectful (runPureEff)
import Hedgehog (forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertLeft, assertRight)
import LarpTools.Fake (World (..), emptyWorld, runFake, runFilesFake)
import LarpTools.Files (FileFailure (..))
import LarpTools.Forge.Release (AssetName (..))
import LarpTools.IOProblem (IOProblem (..))
import LarpTools.Release.Checksum
    ( ChecksumError (..)
    , ChecksumSource (..)
    , judge
    , parseBodyLines
    , parseSumsFile
    , promote
    , sourcesFor
    , verifiedPath
    , verifiedSha256
    , verifiedSources
    , verifyFile
    )
import LarpTools.Release.Sha256 (Sha256, parseSha256, renderSha256, renderSha256Upper, sha256Strict)
import LarpTools.Release.Spec (ChecksumKind (..))


tests :: TestTree
tests =
    testGroup
        "Release.Checksum"
        [ testCase "a checksum file in either sha256sum mode, CRLF and blank lines included" $ do
            let text = renderSha256Upper shaA <> "  a.zip\r\n\n" <> renderSha256 shaB <> " *b.zip\n" <> renderSha256 shaA <> "  inner file (in both)\n"
            parseSumsFile text @?= Right [(AssetName "a.zip", shaA), (AssetName "b.zip", shaB), (AssetName "inner file (in both)", shaA)]
        , testCase "a checksum file with one damaged line is unreadable as a whole" $ do
            void $ assertLeft $ parseSumsFile $ renderSha256 shaA <> "  a.zip\n" <> T.drop 1 (renderSha256 shaB) <> "  b.zip\n"
            void $ assertLeft $ parseSumsFile $ renderSha256 shaA <> "a.zip\n"
            void $ assertLeft $ parseSumsFile $ renderSha256 shaA <> "  \n"
            void $ assertLeft $ parseSumsFile $ renderSha256 shaA <> " *\n"
            void $ assertRight $ parseSumsFile $ renderSha256 shaA <> "  a.zip\n"
        , testCase "the notes' NAME  HEX lines; prose and other shapes are skipped" $ do
            let body =
                    T.unlines
                        [ "### Checksums (SHA-256)"
                        , "```"
                        , "a.zip     " <> renderSha256Upper shaA
                        , "bin/x.exe " <> renderSha256Upper shaB
                        , "b.zip is " <> renderSha256 shaB
                        , "c.zip " <> T.take 63 (renderSha256 shaB)
                        , "```"
                        ]
            parseBodyLines body @?= [(AssetName "a.zip", shaA), (AssetName "bin/x.exe", shaB)]
        , testCase "sources in the spec's order, each entry for the name counted" $ do
            let sums = Just (AssetName "SHA256SUMS.txt", [(AssetName "a.zip", shaA), (AssetName "b.zip", shaB)])
                body = [(AssetName "a.zip", shaA), (AssetName "a.zip", shaB)]
            sourcesFor (SumsFileKind :| [BodyLineKind]) sums body (AssetName "a.zip")
                @?= [(SumsFile (AssetName "SHA256SUMS.txt"), shaA), (BodyLine, shaA), (BodyLine, shaB)]
            sourcesFor (BodyLineKind :| [SumsFileKind]) sums [] (AssetName "b.zip") @?= [(SumsFile (AssetName "SHA256SUMS.txt"), shaB)]
            sourcesFor (SumsFileKind :| [BodyLineKind]) Nothing [] (AssetName "a.zip") @?= []
        , testCase "judge: agreeing sources that match pass; a disagreement or a mismatch is refused" $ do
            judge ((SumsFile sumsName, shaA) :| [(BodyLine, shaA)]) shaA @?= Right ()
            judge ((SumsFile sumsName, shaA) :| [(BodyLine, shaB)]) shaA @?= Left (SourcesDisagree ((SumsFile sumsName, shaA) :| [(BodyLine, shaB)]))
            judge ((BodyLine, shaA) :| []) shaB @?= Left (Mismatch shaB ((BodyLine, shaA) :| []))
        , testProperty "judge accepts exactly when every source names the file's SHA-256" $ property $ do
            pool <- forAll $ Gen.element [[shaA], [shaA, shaB]]
            sources <- forAll $ Gen.nonEmpty (Range.linear 1 4) $ (,) <$> Gen.element [BodyLine, SumsFile sumsName] <*> Gen.element pool
            actual <- forAll $ Gen.element [shaA, shaB]
            (judge sources actual == Right ()) === all ((== actual) . snd) sources
        , testCase "verifyFile: a matching file is Verified, with its SHA-256 and sources" $ do
            let world = emptyWorld {files = Map.fromList [("/d/a.zip", "zip a")]}
                (result, _, _) = runPureEff $ runFake world $ runFilesFake $ verifyFile ((SumsFile sumsName, shaOf "zip a") :| []) "/d/a.zip"
            verified <- assertRight result
            (verifiedPath verified, verifiedSha256 verified, verifiedSources verified) @?= ("/d/a.zip", shaOf "zip a", SumsFile sumsName :| [])
        , testCase "verifyFile: other bytes are a Mismatch; a missing file Unhashable" $ do
            let world = emptyWorld {files = Map.fromList [("/d/a.zip", "zip a, corrupt")]}
                (bad, _, _) = runPureEff $ runFake world $ runFilesFake $ verifyFile ((BodyLine, shaOf "zip a") :| []) "/d/a.zip"
                (gone, _, _) = runPureEff $ runFake world $ runFilesFake $ verifyFile ((BodyLine, shaOf "zip a") :| []) "/d/b.zip"
            bad @?= Left (Mismatch (shaOf "zip a, corrupt") ((BodyLine, shaOf "zip a") :| []))
            gone @?= Left (Unhashable $ FileFailure "/d/b.zip" Missing)
        , testCase "promote moves a verified file to a free path, and never over another" $ do
            let world = emptyWorld {files = Map.fromList [("/d/.a.part", "zip a"), ("/d/taken.zip", "mine")]}
                program to = do
                    verified <- verifyFile ((BodyLine, shaOf "zip a") :| []) "/d/.a.part"
                    either (pure . Left . show) (fmap (either (Left . show) (Right . verifiedPath)) . (`promote` to)) verified
                (moved, after, _) = runPureEff $ runFake world $ runFilesFake $ program "/d/a.zip"
                (refused, kept, _) = runPureEff $ runFake world $ runFilesFake $ program "/d/taken.zip"
            moved @?= Right "/d/a.zip"
            Map.keys after.files @?= ["/d/a.zip", "/d/taken.zip"]
            void $ assertLeft refused
            Map.lookup "/d/taken.zip" kept.files @?= Just "mine"
        , testCase "parseSha256 reads either case and refuses other lengths and digits" $ do
            parseSha256 (renderSha256Upper shaA) @?= Right shaA
            void $ assertLeft $ parseSha256 $ T.take 63 $ renderSha256 shaA
            void $ assertLeft $ parseSha256 $ "g" <> T.drop 1 (renderSha256 shaA)
        ]
  where
    sumsName = AssetName "SHA256SUMS.txt"
    shaA = shaOf "a"
    shaB = shaOf "b"


shaOf :: BS.ByteString -> Sha256
shaOf = sha256Strict
