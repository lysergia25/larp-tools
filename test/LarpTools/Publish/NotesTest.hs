{- | The release texts from typed facts: the change list's forms (a pull
request, an upstream branch, stacking, hardening, an extra change), the
help-test lines, the cache sentences, the not-tested wording, the lead,
the install text in plain form, BUILD.txt; and the refusals (a blank
lead, a body that would notify, a template without its "Going back"
heading or with an unknown placeholder).
-}
module LarpTools.Publish.NotesTest
    ( tests
    , sampleFacts
    , sampleRendering
    , sampleTemplate
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (fromGregorian)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Data.Text qualified as T

import LarpTools.Assert (assertContains, assertLeft, assertNotContains, assertRight)
import LarpTools.Build (fullSha)
import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), Sha, Tag (..), renderSha)
import LarpTools.Publish.Facts (Adds (..), Change (..), Extra (..), Facts (..), Switch (..), SwitchKind (..), decodeFacts, encodeFacts)
import LarpTools.Publish.Markup (RepoSide (..), Site (..), renderMarkdown, renderPlain)
import LarpTools.Publish.MarkupTest (testSite)
import LarpTools.Publish.Notes
    ( NotesError (..)
    , Rendering (..)
    , Testing (..)
    , buildTxt
    , changeInlines
    , installMarkdown
    , installText
    , notesBody
    , switchInlines
    )
import LarpTools.Release.Sha256 (renderSha256Upper, sha256Strict)
import LarpTools.Release.Spec (CacheLabel (..))


tests :: TestTree
tests =
    testGroup
        "Publish.Notes"
        [ testCase "the change list's forms, in markdown and plain text" $ do
            let md c = renderMarkdown $ changeInlines testSite base c
                plain c = renderPlain $ changeInlines testSite base c
            md upstreamMain
                @?= "[LarpCity main at " <> T.take 8 (sha "aaa") <> "](https://forge.example/larpcity/larp/commit/" <> sha "aaa" <> ") (2026-12-09), adding [1 commit](https://forge.example/larpcity/larp/compare/" <> sha "ba5e" <> "..." <> sha "aaa" <> ") to the base release"
            md pull700
                @?= "[#700](https://forge.example/larpcity/larp/pulls/700) Shadow fix, plus: Feat: fix for [#12](https://forge.example/larpcity/larp/issues/12) and [owner/x issue 5](https://github.com/owner/x/issues/5), thanks someone, adding [2 commits](https://forge.example/user01/larp/compare/" <> sha "ba5e" <> "..." <> sha "fea7" <> ") to the base release"
            plain pull700
                @?= "#700 Shadow fix, plus: Feat: fix for #12 (https://forge.example/larpcity/larp/issues/12) and owner/x issue 5 (https://github.com/owner/x/issues/5), thanks someone, adding 2 commits (https://forge.example/user01/larp/compare/" <> sha "ba5e" <> "..." <> sha "fea7" <> ") to the base release"
            md hardened
                @?= "[#600](https://forge.example/larpcity/larp/pulls/600) Fix [#77](https://forge.example/larpcity/larp/issues/77), with hardening from this fork ([2 commits](https://forge.example/user01/larp/compare/" <> sha "d00" <> "..." <> sha "4a7d" <> "))"
            md (ExtraChange ("cut one" :| ["cut two"])) @?= "extra change: 2 commits: cut one; cut two"
            md (ExtraChange ("lone change" :| [])) @?= "extra change: lone change"
        , testCase "help-test lines: undo, then the experiment, each naming its pull request" $ do
            renderMarkdown (switchInlines testSite undo600)
                @?= "If shadow detail looks wrong, try `LARP_FIX600=0` in `~/.config/larp/linux.env`: if that fixes it, the cause is [#600](https://forge.example/larpcity/larp/pulls/600)."
            renderMarkdown (switchInlines testSite try700)
                @?= "**Experiment (off by default):** `LARP_TRY700=1` in `~/.config/larp/linux.env` turns on the new shadow filter. Watch for blocky shadow edges. It comes with [#700](https://forge.example/larpcity/larp/pulls/700)."
        , testCase "a played body: sections in order, provenance, the SHA-256 table, no not-tested wording" $ do
            body <- assertRight $ notesBody sampleRendering Nothing zipSha
            let ls = T.lines body
            take 2 ls @?= ["## LarpCity `v1.2.6-linux-rc.1` + extra changes: Linux / Proton (unofficial)", ""]
            [l | l <- ls, "### " `T.isPrefixOf` l] @?= ["### What's in it", "### Help test", "### Source", "### SHA-256", "### What this is", "### Going back"]
            assertContains "\nIt was built locally from that commit.\n" body
            assertContains "Official LarpCity builds come only from https://forge.example/larpcity/larp/releases." body
            assertContains "> - **Shader cache:** the first start after updating rebuilds the shader cache. It is slow, but only once.\n" body
            assertContains ("| `z.zip` | `" <> renderSha256Upper zipSha <> "` |") body
            assertNotContains "tested locally" (T.toLower body)
        , testCase "an unplayed body: the warning first after the title, the BUILD.txt line, the install text's" $ do
            let r = sampleRendering {testing = Unplayed}
            body <- assertRight $ notesBody r Nothing zipSha
            take 2 (drop 2 $ T.lines body)
                @?= [ "> [!WARNING]"
                    , "> **Not tested locally yet.** This build passed its automated tests and builds, but has not been run locally yet. If you want a build known to work, use the official [LarpCity v1.2.6-linux-rc.1](https://forge.example/larpcity/larp/releases/tag/v1.2.6-linux-rc.1) instead. If something goes wrong, go back as described under \"Going back\" below."
                    ]
            T.lines (buildTxt r) !! 2 @?= "Tested locally before release: no\r"
            install <- assertRight $ installText r
            assertContains "Not tested locally yet. This build passed" (T.concat $ take 1 $ T.lines install)
            assertContains "described under \"GOING BACK\" below." (T.unwords $ T.words install)
        , testCase "the lead comes first, under the title; a blank lead and a notifying one are refused" $ do
            body <- assertRight $ notesBody sampleRendering (Just "**Fixes a hang.**\n\nCheck it.\n") zipSha
            take 5 (T.lines body) @?= ["## LarpCity `v1.2.6-linux-rc.1` + extra changes: Linux / Proton (unofficial)", "", "**Fixes a hang.**", "", "Check it."]
            assertLeft (notesBody sampleRendering (Just "\n  \n") zipSha) >>= (@?= BlankLead)
            assertLeft (notesBody sampleRendering (Just "see #12") zipSha) >>= (@?= WouldNotify ["#N outside a link label: #12"])
        , testCase "each cache label renders its own sentence once" $
            mapM_
                ( \(label, want) -> do
                    md <- assertRight $ installMarkdown sampleRendering {facts = sampleFacts {cache = label}}
                    length [l | l <- T.lines md, "Shader cache:" `T.isPrefixOf` l] @?= 1
                    assertContains want md
                )
                [ (Full, "Shader cache: the first start after updating rebuilds the shader cache. It is slow, but only once.")
                , (PartialOrFull, "Shader cache: the first start after updating may rebuild some or all of the shader cache. It can be slow, but only once.")
                , (ProbablyNone, "Shader cache: the shader cache should be reused, so the first start should take the usual time.")
                ]
        , testCase "the template must have its Going back heading and no unknown placeholder" $ do
            assertLeft (installMarkdown sampleRendering {template = "no heading {zip}"}) >>= (@?= NoGoingBack)
            assertLeft (installMarkdown sampleRendering {template = sampleTemplate <> "{other}"}) >>= (@?= UnknownPlaceholder "{other}")
        , testCase "BUILD.txt: CRLF lines, the snapshot, the commit, the change list in plain text" $ do
            let txt = buildTxt sampleRendering
            all ("\r" `T.isSuffixOf`) (T.lines txt) @?= True
            take 1 (T.lines txt) @?= ["LarpCity v1.2.6-linux-rc.1 + extra changes - Linux/Proton (UPDATE, unofficial)\r"]
            assertContains ("Commit: " <> sha "c0de" <> "\r\n") txt
            assertContains "Source: https://forge.example/user01/larp/src/branch/play-20261208T035900Z\r\n" txt
            assertContains ("Includes: LarpCity main at " <> T.take 8 (sha "aaa") <> " (2026-12-09), adding 1 commit (") txt
            assertContains "Shader Cache Impact: FULL vs v1.2.6-linux-rc.1\r\n" txt
        , testCase "the plain install text wraps at 72 columns, never inside a URL, and keeps a code line whole" $ do
            let long = sampleRendering {site = testSite {web = "https://a-rather-long-forge-host-name-for-wrapping.example"}}
            txt <- assertRight $ installText long
            assertContains "https://a-rather-long-forge-host-name-for-wrapping.example/larpcity/larp/releases/tag/v1.2.6-linux-rc.1" txt
            assertContains "\nsha256sum z.zip\n" txt
            assertNotContains "`" txt
            assertNotContains "](" txt
            all (\l -> T.length l <= 72 || T.any (== '/') l) (T.lines txt) @?= True
        , testCase "facts.json round-trips" $ do
            back <- assertRight $ decodeFacts $ encodeFacts sampleFacts
            back @?= sampleFacts
        ]
  where
    zipSha = sha256Strict "zip"


sha :: Text -> Text
sha = renderSha . fullSha


base :: Sha
base = fullSha "ba5e"


upstreamMain, pull700, hardened :: Change
upstreamMain = UpstreamAt {name = "main", at = fullSha "aaa", date = fromGregorian 2026 12 9, count = 1}
pull700 =
    PullChange
        { number = ForgeNumber 700
        , title = "Shadow fix"
        , extra = Just $ Plus "Feat: fix for #12 and owner/x#5, thanks @someone"
        , adds = Just Adds {count = 2, side = ForkSide, tip = fullSha "fea7"}
        }
hardened = PullChange {number = ForgeNumber 600, title = "Fix #77", extra = Just $ Hardening 2 (fullSha "d00") (fullSha "4a7d"), adds = Nothing}


undo600, try700 :: Switch
undo600 = Switch {kind = Undo "shadow detail", number = ForgeNumber 600, variable = "LARP_FIX600", value = "0"}
try700 = Switch {kind = Try "turns on the new shadow filter" "blocky shadow edges", number = ForgeNumber 700, variable = "LARP_TRY700", value = "1"}


-- | Facts like the old fixture's.
sampleFacts :: Facts
sampleFacts =
    Facts
        { release = Tag "v1.2.6-linux-rc.1"
        , baseCommit = base
        , commit = fullSha "c0de"
        , snapshot = BranchName "play-20261208T035900Z"
        , cache = Full
        , changes = [upstreamMain, pull700, hardened, ExtraChange ("lone change" :| [])]
        , switches = [undo600, try700]
        }


-- | A small install template with every placeholder and the heading.
sampleTemplate :: Text
sampleTemplate =
    T.unlines
        [ "### What this is"
        , ""
        , "It is LarpCity {release}. Get it here: {release_url}"
        , ""
        , "1. Download `{zip}` from the release page and extract it into the folder that holds your Larp folder, not into the Larp folder itself."
        , ""
        , "{cache_impact}"
        , ""
        , "`echo \"{exe_sha}  Larp/bin/larp.exe\" | sha256sum -c`"
        , ""
        , "### Going back"
        , ""
        , "Extract the official {release} UPDATE zip (`{official_zip}`, from {release_url}) the same way."
        , ""
        , "`sha256sum {zip}`"
        ]


-- | A played rendering of 'sampleFacts'.
sampleRendering :: Rendering
sampleRendering =
    Rendering
        { site = testSite
        , facts = sampleFacts
        , testing = Played
        , template = sampleTemplate
        , zipName = "z.zip"
        , exeSha = sha256Strict "exe"
        , officialZip = "larp-v1.2.6-linux-rc.1-linux-UPDATE.zip"
        , tester = Nothing
        }
