{- | The release spec as committed, its refusals, the cache-label rules
(against release-notes.py's @cache_impact@), and BUILD.txt.
-}
module LarpTools.Release.SpecTest
    ( tests
    ) where

import Control.Monad (void)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty (..))
import Hedgehog (evalEither, evalIO, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Text qualified as T
import Data.Text.IO qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Forge.Release (AssetName (..))
import LarpTools.Forge.Types (Tag (..))
import LarpTools.Release.AssetKind (AssetKind (..))
import LarpTools.Release.BuildTxt (BuildTxt (..), buildField, parseBuildTxt, renderBuildTxt)
import LarpTools.Release.Spec (BuildTxtSpec (..), CacheLabel (..), ChecksumKind (..), ReleaseSpec (..), cacheLabel, candidateNames, loadSpec, mkNamePattern, parseSpec, patternName, renderCacheLabel, renderNamePattern, splitTag)


tests :: TestTree
tests =
    testGroup
        "Release.Spec"
        [ testCase "the committed spec decodes to its values" $ do
            spec <- committed
            candidateNames spec FullZip (Tag "v1.3.1-linux-rc.3")
                @?= map AssetName ["larp-v1.3.1-linux-rc.3-linux-FULL.zip", "larp-v1.3.1-linux-rc.3-linux-linux-FULL.zip", "larp-v1.3.1-linux-rc.3-linux-proton-FULL.zip", "larp-v1.3.1-linux-linux-rc.3-linux-FULL.zip"]
            candidateNames spec UpdateZip (Tag "v1.3.0")
                @?= map AssetName ["larp-v1.3.0-linux-UPDATE.zip", "larp-v1.3.0-linux-linux-UPDATE.zip", "larp-v1.3.0-linux-proton-UPDATE.zip"]
            candidateNames spec FullZip (Tag "v1.4-rc.1")
                @?= map AssetName ["larp-v1.4-rc.1-linux-FULL.zip", "larp-v1.4-rc.1-linux-linux-FULL.zip", "larp-v1.4-rc.1-linux-proton-FULL.zip", "larp-v1.4-linux-rc.1-linux-FULL.zip"]
            candidateNames spec UpdateZip (Tag "v1.4-rc.1")
                @?= map AssetName ["larp-v1.4-rc.1-linux-UPDATE.zip", "larp-v1.4-rc.1-linux-linux-UPDATE.zip", "larp-v1.4-rc.1-linux-proton-UPDATE.zip", "larp-v1.4-linux-rc.1-linux-UPDATE.zip"]
            spec.sumsFiles @?= AssetName "SHA256SUMS.txt" :| [AssetName "sha256.txt"]
            spec.checksumSources @?= SumsFileKind :| [BodyLineKind]
            spec.buildTxt.headerLines @?= 2
            spec.inputsDir @?= ".github/fork-release"
            spec.shaderInputs @?= "shaders" :| ["apps/larp/build.rs", "apps/larp/build_support"]
            toList spec.packaging @?= ["README.txt", "README-LINUX.txt", "configure.cmd", "series-x.cmd", "series-s.cmd", "bin/configure.ps1", "bin/launch.ps1"]
        , testCase "an unknown key, an unknown label and a source kind are refused, naming them" $ do
            text <- T.readFile "spec/releases.toml"
            unknown <- assertLeft $ parseSpec $ text <> "\n[extra]\nx = 1\n"
            assertContains "extra" $ T.unlines unknown
            label <- assertLeft $ parseSpec $ T.replace "label = \"partial-or-full\"" "label = \"partial\"" text
            assertContains "partial" $ T.unlines label
            source <- assertLeft $ parseSpec $ T.replace "sources = [\"sums-file\", \"body-line\"]" "sources = [\"github-digest\"]" text
            assertContains "github-digest" $ T.unlines source
            void $ assertRight $ parseSpec text
        , testCase "an empty pattern list and a pattern without {tag} are refused" $ do
            text <- T.readFile "spec/releases.toml"
            void $ assertLeft $ parseSpec $ T.replace "sums-files = [\"SHA256SUMS.txt\", \"sha256.txt\"]" "sums-files = []" text
            void $ assertLeft $ parseSpec $ T.replace "\"larp-{tag}-linux-proton-FULL.zip\"" "\"larp-linux-FULL.zip\"" text
        , testCase "mkNamePattern: exactly one {tag}, or {version} then {pre} once each; no other brace" $ do
            void $ assertRight $ mkNamePattern "a-{tag}-b.zip"
            void $ assertLeft $ mkNamePattern "a-b.zip"
            void $ assertLeft $ mkNamePattern "{tag}-{tag}"
            void $ assertLeft $ mkNamePattern "{tag}-{x}"
            split <- assertRight $ mkNamePattern "a-{version}-c{pre}-b.zip"
            renderNamePattern split @?= "a-{version}-c{pre}-b.zip"
            patternName split (Tag "v1.4-rc.1") @?= Just (AssetName "a-v1.4-c-rc.1-b.zip")
            void $ assertLeft $ mkNamePattern "a-{version}-b.zip"
            void $ assertLeft $ mkNamePattern "a-{pre}-{version}-b.zip"
            void $ assertLeft $ mkNamePattern "{version}-{version}{pre}"
            void $ assertLeft $ mkNamePattern "{version}{pre}-{pre}"
            void $ assertLeft $ mkNamePattern "{tag}-{pre}"
            void $ assertLeft $ mkNamePattern "{version}{pre}-{x}"
        , testCase "splitTag: v and dot-separated numbers, then the rest; nothing for a tag without a version" $ do
            splitTag (Tag "v1.4-rc.1") @?= Just ("v1.4", "-rc.1")
            splitTag (Tag "v1.3.1-linux-rc.3") @?= Just ("v1.3.1", "-linux-rc.3")
            splitTag (Tag "v1.4") @?= Just ("v1.4", "")
            map (splitTag . Tag) ["1.4-rc.1", "v-rc.1", "v1..4-rc.1", "v1.4.-rc.1", "nightly"] @?= replicate 5 Nothing
            split <- assertRight $ mkNamePattern "a-{version}{pre}.zip"
            patternName split (Tag "nightly") @?= Nothing
        , testCase "cache labels as release-notes.py's cache_impact gives them" $ do
            spec <- committed
            let label = cacheLabel spec.cacheRules
            map
                (renderCacheLabel . label)
                [ ["crates/larp-shader/src/emit.rs"]
                , ["crates/larp-gpu/src/shader_cache.rs"]
                , ["shaders/replace/0123.views"]
                , ["crates/larp-gpu/src/pipeline/blob.rs"]
                , ["crates/larp-gpu/src/pipeline/blob.rs", "shaders/x.hlsl"]
                , ["crates/larp-gpu/src/host.rs", "docs/linux.md"]
                , []
                ]
                @?= ["FULL", "FULL", "FULL", "PARTIAL or FULL possible", "FULL", "probably none", "probably none"]
        , testCase "a rule matches its path and what is under it, not a longer name beside it" $ do
            spec <- committed
            cacheLabel spec.cacheRules ["shaders"] @?= Full
            cacheLabel spec.cacheRules ["shaders-old/x"] @?= ProbablyNone
            cacheLabel spec.cacheRules ["crates/larp-shader-tests/x.rs"] @?= ProbablyNone
            cacheLabel spec.cacheRules ["crates/larp-gpu/src/shader_cache.rs.orig"] @?= ProbablyNone
        , testProperty "more changed paths never lower the label" $ property $ do
            spec <- liftSpec
            let paths = Gen.element ["shaders/a", "crates/larp-shader/b.rs", "crates/larp-gpu/src/pipeline/c.rs", "docs/d.md", "crates/larp-gpu/src/e.rs"]
            a <- forAll $ Gen.list (Range.linear 0 5) paths
            b <- forAll $ Gen.list (Range.linear 0 5) paths
            max (cacheLabel spec.cacheRules a) (cacheLabel spec.cacheRules b) === cacheLabel spec.cacheRules (a <> b)
        , testCase "BUILD.txt: upstream's file parses to its fields and renders back byte for byte" $ do
            spec <- committed
            raw <- T.readFile "test/fixtures/build-official.txt"
            parsed <- assertRight $ parseBuildTxt spec.buildTxt raw
            buildField "Commit" parsed @?= Just "9583b790ebb20a7156f4e5c223cc51347438efcb"
            length parsed.header @?= 2
            renderBuildTxt parsed @?= raw
        , testCase "BUILD.txt: a missing field, one out of order or a line after them is refused" $ do
            spec <- committed
            raw <- T.readFile "test/fixtures/build-official.txt"
            let ls = T.splitOn "\r\n" raw
            void $ assertLeft $ parseBuildTxt spec.buildTxt $ T.intercalate "\r\n" $ filter (not . ("Commit:" `T.isPrefixOf`)) ls
            void $ assertLeft $ parseBuildTxt spec.buildTxt $ T.intercalate "\r\n" $ take 2 ls <> [ls !! 3, ls !! 2] <> drop 4 ls
            void $ assertLeft $ parseBuildTxt spec.buildTxt $ raw <> "Extra: x\r\n"
        , testProperty "BUILD.txt round-trips" $ property $ do
            spec <- liftSpec
            let line = Gen.text (Range.linear 0 30) $ Gen.filter (`notElem` ['\r', '\n']) Gen.unicode
            header <- forAll $ Gen.list (Range.singleton 2) line
            values <- forAll $ traverse (const line) $ toList spec.buildTxt.fields
            let file = BuildTxt {header, fields = zip (toList spec.buildTxt.fields) values}
            parseBuildTxt spec.buildTxt (renderBuildTxt file) === Right file
        ]
  where
    committed = loadSpec "spec/releases.toml" >>= assertRight
    liftSpec = evalIO (loadSpec "spec/releases.toml") >>= evalEither
