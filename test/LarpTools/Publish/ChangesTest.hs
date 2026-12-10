{- | The change list decided from gathered lines (no git, no forge): each
pull request once, at the line about it or the first carrying it; a
known one never; plus and stacking; hardened branches; extra changes;
the refusals. Also which refs are what, what a branch carries, and the
switches file.
-}
module LarpTools.Publish.ChangesTest
    ( tests
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (fromGregorian)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Build (fullSha)
import LarpTools.Forge.Types (ForgeNumber (..), Sha)
import LarpTools.Publish.Changes
    ( Candidate (..)
    , ChangesError (..)
    , Detail (..)
    , HardenCounts (..)
    , Line (..)
    , PullInfo (..)
    , RefKind (..)
    , applicableSwitches
    , carriedOf
    , classifyRef
    , describeChangesError
    , parseSwitches
    , planChanges
    , titlesNeeded
    )
import LarpTools.Publish.Facts (Adds (..), Change (..), Extra (..), Switch (..), SwitchKind (..))
import LarpTools.Publish.Markup (RepoSide (..))
import LarpTools.Publish.MarkupTest (testShiftedSite, testSite)
import LarpTools.Publish.Numbers (ImportedNumber (..))


tests :: TestTree
tests =
    testGroup
        "Publish.Changes"
        [ testCase "refs: upstream branches and PRs, hardened and own branches (a remote's copy too), the tooling branch" $ do
            map
                (classifyRef "user01")
                ["upstream/main", "upstream-pr/600", "user01/harden-600", "exzotik/user01/harden-4021", "user01/lone", "origin/user01/other", "user01/fork-release-ci", "origin/x"]
                @?= [ UpstreamRef "main"
                    , UpstreamPrRef (ImportedNumber 600)
                    , HardenRef (ImportedNumber 600)
                    , HardenRef (ImportedNumber 4021)
                    , OwnRef "user01/lone"
                    , OwnRef "user01/other"
                    , ToolingRef
                    , OtherRef
                    ]
        , testCase "each PR once: carried first, the line's own last with its plus and count; a moved PR ref still names the PR" $ do
            changes <- assertRight $ planChanges Set.empty linesOfFixture titles
            changes
                @?= [ pr 650 "Cache fix" Nothing Nothing
                    , pr 3500 "Own fix" (Just $ Plus "own local") (Just $ Adds 3 ForkSide (fullSha "0e"))
                    , pr 700 "Shadow fix" (Just $ Plus "Feat: fix") (Just $ Adds 2 ForkSide (fullSha "fea7"))
                    , ExtraChange ("stack change" :| [])
                    , pr 600 "Fix" (Just $ Hardening 2 (fullSha "d00") (fullSha "4a7d")) (Just $ Adds 4 ForkSide (fullSha "4a7d"))
                    , pr 720 "Adopted fix" Nothing (Just $ Adds 2 ForkSide (fullSha "9e"))
                    ]
            assertRight (titlesNeeded Set.empty linesOfFixture) >>= (@?= [ForgeNumber 650, ForgeNumber 700, ForgeNumber 720])
        , testCase "an upstream branch line always counts; an upstream-pr line is compared on upstream" $ do
            changes <-
                assertRight $
                    planChanges
                        Set.empty
                        [ line "upstream/main" "aaa" 1 $ UpstreamLine "main" (fromGregorian 2026 12 9)
                        , line "upstream-pr/3531" "3531" 3 $ PrLine (info 3531 "Guard" "3531")
                        ]
                        titles
            changes
                @?= [ UpstreamAt {name = "main", at = fullSha "aaa", date = fromGregorian 2026 12 9, count = 1}
                    , pr 3531 "Guard" Nothing (Just $ Adds 3 UpstreamSide (fullSha "3531"))
                    ]
        , testCase "a PR the base or an upstream branch holds whole is never listed" $ do
            changes <- assertRight $ planChanges (Set.singleton (ForgeNumber 700)) [line "user01/feat" "fea7" 1 $ BranchLine Nothing (carries [(700, "fea7")]) ["Feat: fix"]] titles
            changes @?= [ExtraChange ("Feat: fix" :| [])]
        , testCase "refused: two lines about one PR, a hardened branch carrying another, a hardened branch's shape, a line adding nothing" $ do
            assertLeft (planChanges Set.empty [line "upstream-pr/600" "a" 1 $ PrLine (info 600 "Fix" "a"), harden 2 2 Map.empty] titles)
                >>= (@?= TwiceAbout (ForgeNumber 600) "origin/user01/harden-600")
            e <- assertLeft $ planChanges Set.empty [harden 2 2 (carries [(700, "fea7")])] titles
            e @?= HardenCarries "origin/user01/harden-600" (ForgeNumber 600) [ForgeNumber 700]
            assertContains "carries #700 besides #600" (describeChangesError e)
            assertLeft (planChanges Set.empty [harden 2 3 Map.empty] titles) >>= (@?= HardenShape "user01/harden-600")
            assertLeft (planChanges Set.empty [line "user01/empty" "e" 0 $ BranchLine Nothing Map.empty []] titles) >>= (@?= AddsNothing "user01/empty")
            -- Positive controls: the same lines, well formed.
            _ <- assertRight $ planChanges Set.empty [harden 2 2 Map.empty] titles
            _ <- assertRight $ planChanges Set.empty [harden 0 5 Map.empty] titles
            pure ()
        , testCase "what a branch carries: refs it leaves at a head, or at a commit no other ref had" $ do
            let c n leaves heads = Candidate {number = ImportedNumber n, leaves = fullSha leaves, heads = Set.fromList (map fullSha heads)}
            carriedOf [c 700 "b" ["a", "b"], c 710 "b" ["c"]] @?= Map.fromList [(ImportedNumber 700, fullSha "b")]
            carriedOf [c 720 "b1" ["c1"]] @?= Map.fromList [(ImportedNumber 720, fullSha "b1")]
        , testCase "switches: undo and try lines, the PRs carried only, shifted on a shifted host; a bad line names its number" $ do
            parsed <- assertRight $ parseSwitches "switches" "# c\nundo 600 LARP_FIX600=0 | shadow detail\ntry 4887 LARP_X=1 | does | watch\nundo 999 LARP_Y=0 | sky\n"
            map snd (applicableSwitches testSite (Set.fromList [ForgeNumber 600, ForgeNumber 4887]) parsed)
                @?= [ Switch {kind = Undo "shadow detail", number = ForgeNumber 600, variable = "LARP_FIX600", value = "0"}
                    , Switch {kind = Try "does" "watch", number = ForgeNumber 4887, variable = "LARP_X", value = "1"}
                    ]
            map fst (applicableSwitches testShiftedSite (Set.fromList [ForgeNumber 4888]) parsed) @?= [3]
            refusedSwitches "# x\nundo 600 LARP_FIX600 | the shadows\n" >>= (@?= SwitchesLine "switches" 2 badLine)
            refusedSwitches "try 600 LARP_FIX600=1 | only one text\n" >>= (@?= SwitchesLine "switches" 1 badLine)
        ]
  where
    refusedSwitches text = either pure (const $ assertFailure "the switches file was accepted") $ parseSwitches "switches" text
    badLine = "not 'undo <PR> LARP_<NAME>=<value> | <area>' or 'try <PR> LARP_<NAME>=<value> | <what it does> | <what to watch for>'"


pr :: Integer -> Text -> Maybe Extra -> Maybe Adds -> Change
pr n title extra adds = PullChange {number = ForgeNumber (fromInteger n), title, extra, adds}


info :: Integer -> Text -> Text -> PullInfo
info n title headSha = PullInfo {number = ForgeNumber (fromInteger n), title, headSha = Just (fullSha headSha)}


line :: Text -> Text -> Integer -> Detail -> Line
line ref merged adds detail = Line {ref, merged = fullSha merged, subject = subjectOf ref, addsToBase = fromInteger adds, detail}
  where
    subjectOf = \case
        "user01/own" -> "own local"
        "user01/feat" -> "Feat: fix"
        _ -> "a subject"


carries :: [(Integer, Text)] -> Map.Map ForgeNumber Sha
carries xs = Map.fromList [(ForgeNumber (fromInteger n), fullSha s) | (n, s) <- xs]


harden :: Integer -> Integer -> Map.Map ForgeNumber Sha -> Line
harden own since carried =
    line "origin/user01/harden-600" "4a7d" 4 $
        HardenLine "user01/harden-600" (info 600 "Fix" "600") carried HardenCounts {own = fromInteger own, lastMerge = fullSha "d00", sinceLastMerge = fromInteger since}


-- | The old fixture's lines: our own PR's branch (on 650, a commit past
-- the PR's head), feat (carrying 700), stack (feat + one), a hardened
-- 600, pre (adopted by 720, which moved on).
linesOfFixture :: [Line]
linesOfFixture =
    [ line "user01/own" "0e" 3 $ BranchLine (Just $ info 3500 "Own fix" "0d") (carries [(650, "650")]) ["own fix", "own local"]
    , line "user01/feat" "fea7" 2 $ BranchLine Nothing (carries [(700, "700")]) ["Feat: fix"]
    , line "user01/stack" "57a" 3 $ BranchLine Nothing (carries [(700, "700")]) ["stack change"]
    , harden 2 2 Map.empty
    , line "user01/pre" "9e" 2 $ BranchLine Nothing (carries [(720, "9e")]) ["pr 720 start", "pre fix"]
    ]


titles :: Map.Map ForgeNumber PullInfo
titles = Map.fromList [(n, i) | i@PullInfo {number = n} <- [info 650 "Cache fix" "650", info 700 "Shadow fix" "700", info 720 "Adopted fix" "720"]]
