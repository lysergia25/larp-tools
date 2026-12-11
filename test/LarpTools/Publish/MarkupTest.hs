{- | Imported text made safe, the links' forms, and the number shift:
unit cases from release-notes.py's tests, and properties (whatever text
comes in, the cleaned body notifies no one and every link is a full URL
on the host or GitHub; the shift moves only numbers from its start).
-}
module LarpTools.Publish.MarkupTest
    ( tests
    , testSite
    , testShiftedSite
    ) where

import Data.Either (fromRight)
import Data.Text (Text)
import Hedgehog (Gen, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Text qualified as T
import Hedgehog qualified as H
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Types (ForgeNumber (..), RepoRef, Tag (..), parseRepoRef)
import LarpTools.Publish.Markup
    ( Inline (..)
    , Segment (..)
    , Site (..)
    , bareRefs
    , branchUrl
    , cleanImported
    , issueUrl
    , linkSpans
    , markdownToPlain
    , notifyProblems
    , pullUrl
    , releaseUrl
    , renderMarkdown
    , renderPlain
    , repoRefs
    )
import LarpTools.Publish.Numbers (ImportedNumber (..), mkNumberShift, noShift, toForge)


tests :: TestTree
tests =
    testGroup
        "Publish.Markup"
        [ testCase "links follow the host's forge: Forgejo's /pulls/N and /src/branch/B, GitHub's /pull/N and /tree/B; the rest alike" $ do
            let gh = testSite {forge = GitHub, web = "https://github.com"}
                n = ForgeNumber 5
            pullUrl testSite n @?= "https://forge.example/larpcity/larp/pulls/5"
            pullUrl gh n @?= "https://github.com/larpcity/larp/pull/5"
            branchUrl testSite "a/b" @?= "https://forge.example/user01/larp/src/branch/a/b"
            branchUrl gh "a/b" @?= "https://github.com/user01/larp/tree/a/b"
            issueUrl gh n @?= "https://github.com/larpcity/larp/issues/5"
            releaseUrl gh (Tag "v1") @?= "https://github.com/larpcity/larp/releases/tag/v1"
        , testCase "a title's @, #N and owner/repo#N become links; brackets become parentheses" $ do
            let md = renderMarkdown $ cleanImported testSite "Fix #77 for owner/x#5 (thanks @bob) [wip]"
            md
                @?= "Fix [#77](https://forge.example/larpcity/larp/issues/77) for [owner/x issue 5](https://github.com/owner/x/issues/5) (thanks bob) (wip)"
            notifyProblems md @?= []
        , testCase "upstream's own owner/repo#N is upstream's issue, shifted on a host that shifts" $ do
            renderMarkdown (cleanImported testShiftedSite "see larpcity/larp#4070 and #4064")
                @?= "see [#4071](https://forge.example/larpcity/larp/issues/4071) and [#4064](https://forge.example/larpcity/larp/issues/4064)"
        , testCase "#N right after a cleaned #N is a link too: the rendered body has a link there, not a digit" $ do
            let md = renderMarkdown $ cleanImported testSite "#1#2"
            md @?= "[#1](https://forge.example/larpcity/larp/issues/1)[#2](https://forge.example/larpcity/larp/issues/2)"
            notifyProblems md @?= []
        , testCase "a #N after a word character or / is no reference (positive control beside it)" $ do
            [n | Found n <- bareRefs "a#5 x/#6 (#7) #8b #9"] @?= [7, 9]
            [r | Found r <- repoRefs "a/b/c#1, x.y/z-w#22a, q/r#3"] @?= [("b/c", 1), ("q/r", 3)]
        , testCase "plain text: a link as label (url), an anchor as its label, no backticks" $ do
            renderPlain [Anchor "#600" "https://u/pulls/600", Str " `x` ", Link "2 commits" "https://u/c", Link "https://a" "https://a"]
                @?= "#600 x 2 commits (https://u/c)https://a"
            markdownToPlain "see [a](https://x/a) and `b` [c d](e f)" @?= "see a (https://x/a) and b [c d](e f)"
            [l | Found l <- linkSpans "[a](b) [c](d e) [f]g"] @?= [("a", "b")]
        , testCase "notifyProblems: @, a bare #N, owner/repo#N; a link label is fine" $ do
            notifyProblems "thanks @bob" @?= ["contains @"]
            notifyProblems "see #12" @?= ["#N outside a link label: #12"]
            notifyProblems "see [x](https://e/x) larpcity/larp#3" @?= ["owner/repo#N reference: larpcity/larp#3"]
            notifyProblems "see [#12](https://forge.example/larpcity/larp/pulls/12)" @?= []
        , testProperty "any imported text, cleaned, notifies no one" $ property $ do
            raw <- forAll noisyText
            notifyProblems (renderMarkdown $ cleanImported testSite raw) === []
            notifyProblems (renderMarkdown $ cleanImported testShiftedSite raw) === []
        , testProperty "every link cleaning makes is a full URL on the host or on GitHub" $ property $ do
            raw <- forAll noisyText
            H.assert $
                and
                    [ "https://forge.example/larpcity/larp/issues/" `T.isPrefixOf` url || "https://github.com/" `T.isPrefixOf` url
                    | Link _ url <- cleanImported testShiftedSite raw
                    ]
        , testProperty "the shift: numbers before its start stay, from it on they move by its size" $ property $ do
            from <- forAll $ Gen.integral (Range.linear 1 10000)
            by <- forAll $ Gen.integral (Range.linear 1 5)
            n <- forAll $ Gen.integral (Range.linear 0 20000)
            let shift = fromRight noShift $ mkNumberShift from by
                ForgeNumber got = toForge shift (ImportedNumber n)
            got === (if n >= from then n + by else n)
            toForge noShift (ImportedNumber n) === ForgeNumber n
        , testProperty "the shift is strictly increasing (no two imports share a number)" $ property $ do
            from <- forAll $ Gen.integral (Range.linear 1 10000)
            by <- forAll $ Gen.integral (Range.linear 1 5)
            a <- forAll $ Gen.integral (Range.linear 0 20000)
            b <- forAll $ Gen.integral (Range.linear 0 20000)
            let shift = fromRight noShift $ mkNumberShift from by
                at n = let ForgeNumber v = toForge shift (ImportedNumber n) in v
            H.assert $ (a < b) == (at a < at b)
        , testCase "mkNumberShift refuses a shift that moves nothing" $ do
            either (const True) (const False) (mkNumberShift 0 1) @?= True
            either (const True) (const False) (mkNumberShift 4065 0) @?= True
        ]


-- | Text with the characters references are made of.
noisyText :: Gen Text
noisyText = Gen.text (Range.linear 0 60) $ Gen.frequency [(6, Gen.element ("#@/[]()abx_.- 0123456789`" :: String)), (1, Gen.unicode)]


-- | The fixture host: upstream larpcity/larp, fork user01/larp, no shift.
testSite :: Site
testSite = Site {forge = Forgejo, web = "https://forge.example", upstream = repo "larpcity/larp", fork = repo "user01/larp", shift = noShift}


-- | The same host with gtahub's shift (from 4065, by 1).
testShiftedSite :: Site
testShiftedSite = testSite {shift = fromRight noShift $ mkNumberShift 4065 1}


repo :: Text -> RepoRef
repo = either (error . T.unpack) id . parseRepoRef
