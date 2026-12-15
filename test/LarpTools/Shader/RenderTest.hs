{- | @shader info@'s text: two golden reports made through the command on
the fakes (programs by hash against a base, and @--all@), every line 80
columns of printable ASCII at most whatever the names, counts as a person
reads them, and the JSON's shape.
-}
module LarpTools.Shader.RenderTest
    ( tests
    ) where

import Data.Aeson (Value (..))
import Data.Char (isAscii, isPrint)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Hedgehog (assert, forAll, property)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy.Char8 qualified as LBC
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Vector qualified as Vector
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertRight)
import LarpTools.Colour (Colouring (..), PaletteColour (..), paint)
import LarpTools.ColourAssert (assertColoured, assertNoEscape, assertUncoloured)
import LarpTools.Cpu (GameState (..))
import LarpTools.Cpu.CoreChoice (CoreChoice (..))
import LarpTools.Shader.Info (InfoInput (..), InfoReport, shaderInfo)
import LarpTools.Shader.InfoTest (FakeAdapter (..), FakeRun (..), exampleHello, fakeProgram, fakeWorld, hashOf, runFakes, sha)
import LarpTools.Shader.Protocol (Count (..), LoopFact (..), Loops (..), ProgramInfo (..), Replaced (..), RuleHit (..), Stage (..))
import LarpTools.Shader.Render (infoJson, renderInfo, showCount)
import LarpTools.Shader.Selection (Selection (..))
import LarpTools.Shader.Settings (noOverrides, resolveSettings)
import LarpTools.Styled (Emphasis (..), emphasise, pieces, plain, plainText)
import LarpTools.Terminal (fitLine)


-- | The fakes' world, with names, rules, a replacement and the budget.
world :: FakeAdapter
world = base {runs = Map.insert (sha 'a') (FakeRun (exampleHello $ Just 65536) headPrograms 5 False) base.runs}
  where
    base = fakeWorld GameRuns
    headPrograms =
        [ withBudget
            True
            (fakeProgram "1111111111111111" Compute [4096, 4096] (Right 100))
                { names = ["scattering:CS_Example_Gather_Classified_0_0123abcd_Wrapped", "scattering:CS_Example_Gather_Classified_0_Copy_With_A_Long_Name_Wrapped"]
                , rules = [RuleHit "WHOLE" (Just "LanePairs"), RuleHit "IDLE_LDS_READS" Nothing]
                }
        , withBudget
            False
            (fakeProgram "2222222222222222" Compute [4096] (Right 999))
                { replaced = Just $ Replaced "2222222222222222.compute.hlsl" True False
                }
        , withBudget False (fakeProgram "3333333333333333" Pixel [] (Left "unsupported at 0x10: a thing"))
        , let p = fakeProgram "5555555555555555" Compute [1048576, 1048576, 1048576, 1048576] (Right 5)
              saturated = Count 18446744073709551615 True
              deepest l = if l.depth == 3 then l {chain = saturated} else l
           in p {loops = (\l -> l {each = map deepest l.each, worstCase = saturated, allLoops = saturated, budgeted = Just False}) <$> p.loops}
        ]
    withBudget b p = p {loops = (\l -> l {budgeted = Just b}) <$> p.loops}


report :: Selection -> IO InfoReport
report selection =
    assertRight $
        fst $
            runFakes world $
                shaderInfo InfoInput {revision = "head", base = Just "base", selection, settings = resolveSettings noOverrides, cores = AutoCores, shaders = "/title/shaders.rpf"}


golden :: FilePath -> Text -> IO ()
golden path got = do
    want <- TE.decodeUtf8 <$> BS.readFile path
    if got == want
        then pure ()
        else assertFailure $ "differs from " <> path <> ":\n" <> T.unpack got


tests :: TestTree
tests =
    testGroup
        "Shader.Render"
        [ testCase "programs by hash against a base: the golden report" $ do
            r <- report $ Programs $ hashOf "1111111111111111" :| map hashOf ["2222222222222222", "3333333333333333", "5555555555555555", "4444444444444444"]
            golden "test/fixtures/shader-info-programs.txt" $ plainText $ renderInfo r
        , testCase "--all against a base: the golden summary" $
            report AllPrograms >>= golden "test/fixtures/shader-info-all.txt" . plainText . renderInfo
        , testCase "both reports: 80 columns of printable ASCII at most" $ do
            texts <- mapM (fmap (plainText . renderInfo) . report) [AllPrograms, Programs $ hashOf "1111111111111111" :| []]
            case [l | l <- concatMap T.lines texts, T.length l > 80 || T.any (\c -> not (isAscii c && isPrint c)) l] of
                [] -> pure ()
                bad -> assertFailure $ show bad
        , testProperty "any line fits: broken at spaces or at 80, non-ASCII made ?" $ property $ do
            line <- forAll $ Gen.text (Range.linear 0 400) $ Gen.frequency [(8, Gen.alphaNum), (2, pure ' '), (1, Gen.element ("é\t-:" :: String))]
            let out = map plainText $ fitLine $ plain line
            assert $ all (\l -> T.length l <= 80 && T.all (\c -> isAscii c && isPrint c) l) out
            -- nothing but spaces is lost
            assert $ T.filter (/= ' ') (T.concat out) == T.filter (/= ' ') (T.map (\c -> if isAscii c && isPrint c then c else '?') line)
        , testProperty "a fitted line keeps its marks: the marked word is still marked, wherever it breaks" $ property $ do
            before <- forAll $ Gen.text (Range.linear 0 120) $ Gen.frequency [(8, Gen.alphaNum), (2, pure ' ')]
            after <- forAll $ Gen.text (Range.linear 0 120) $ Gen.frequency [(8, Gen.alphaNum), (2, pure ' ')]
            let out = fitLine $ plain before <> emphasise Focus "CHANGED" <> plain after
            assert $ T.isInfixOf "CHANGED" $ T.concat [t | l <- out, (Just Focus, t) <- pieces l]
            assert $ null [() | l <- out, (Just _, t) <- pieces l, T.any (`notElem` ("CHANGED" :: String)) t]
        , testCase "coloured: CHANGED, and each changed program of the summary, magenta; the words the same" $ do
            programs <- renderInfo <$> report (Programs $ hashOf "1111111111111111" :| map hashOf ["2222222222222222", "3333333333333333"])
            assertColoured Magenta "CHANGED" programs
            assertUncoloured "unchanged" programs
            summary <- renderInfo <$> report AllPrograms
            assertColoured Magenta "changed" summary
            assertUncoloured "against base: 2 changed" summary
        , testCase "the JSON: never an escape, though the report painted has them (positive control)" $ do
            r <- report $ Programs $ hashOf "2222222222222222" :| []
            assertContains "\ESC[35m" $ paint Coloured $ renderInfo r
            assertNoEscape $ T.pack $ LBC.unpack $ Aeson.encode $ infoJson r
        , testCase "counts as a person reads them" $ do
            map (showCount . (`Count` False)) [0, 99999, 100000, 16777216, 50339840, 68803371008, 99950000]
                @?= ["0", "99999", "1.0e5", "1.7e7", "5.0e7", "6.9e10", "1.0e8"]
            showCount (Count 18446744073709551615 True) @?= ">1.8e19"
        , testCase "the JSON: every program with its base, the placement, the missing hash" $ do
            json <- infoJson <$> report (Programs $ hashOf "2222222222222222" :| [hashOf "4444444444444444"])
            let at k = \case
                    Object o -> KeyMap.lookup k o
                    _ -> Nothing
                first' = \case
                    Array a | not (Vector.null a) -> Just $ Vector.head a
                    _ -> Nothing
                p = at "programs" json >>= first'
            (p >>= at "base" >>= at "change") @?= Just (String "changed")
            (p >>= at "replaced" >>= at "views") @?= Just (Bool True)
            (at "placement" json >>= at "cpus") @?= Just (String "16-31")
            at "missing" json @?= Just (Array $ Vector.fromList [String "4444444444444444"])
            (at "rev" json >>= at "asked") @?= Just (String "head")
        ]
