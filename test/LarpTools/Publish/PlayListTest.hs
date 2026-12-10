{- | The play list: the base line's forms and refusals, the release a
base names, the list against play's merges (moved and pinned refs), and
the snapshot's names.
-}
module LarpTools.Publish.PlayListTest
    ( tests
    ) where

import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Build (fullSha)
import LarpTools.Forge.Types (BranchName (..), Tag (..))
import LarpTools.Publish.PlayList
    ( Base (..)
    , BaseRelease (..)
    , ListLine (..)
    , Merge (..)
    , Names (..)
    , PlayList (..)
    , baseRelease
    , matchList
    , mkStamp
    , parsePlayList
    , playMerges
    , snapshotNames
    )


tests :: TestTree
tests =
    testGroup
        "Publish.PlayList"
        [ testCase "a list: comments cut, one base, refs in order, pins split" $ do
            list <- assertRight $ parsePlayList "# list\nbase: v1.3.1-linux-rc.3  # the tag\n\nupstream/main@3fe1d518  # pinned\nuser01/feat # local\n"
            list.base @?= BaseRef "v1.3.1-linux-rc.3"
            list.lines @?= [ListLine "upstream/main" (Just "3fe1d518"), ListLine "user01/feat" Nothing]
        , testCase "a base line missing, twice, empty, or with words after an unpinned ref is refused" $ do
            assertLeft (parsePlayList "upstream/main\n") >>= assertContains "no base:"
            assertLeft (parsePlayList "base: a\nbase: b\n") >>= assertContains "more than one base:"
            assertLeft (parsePlayList "base:\n") >>= assertContains "empty base:"
            assertLeft (parsePlayList "base: v1.2.6-linux release v1.2.6\n") >>= assertContains "words after its ref"
            assertLeft (parsePlayList "base: upstream/release/linux-v1.3.0@xyz release v1.3.0\n") >>= assertContains "'xyz' is not a hex commit id"
            assertLeft (parsePlayList "base: upstream/release/linux-v1.3.0@9583b790\n") >>= assertContains "release <tag>"
        , testCase "the release a base names: a release branch, a tag, a pinned branch" $ do
            assertRight (baseRelease (BaseRef "upstream/release/linux-v1.2.6-rc.1"))
                >>= (@?= TagRelease (Tag "v1.2.6-linux-rc.1") "upstream/release/linux-v1.2.6-rc.1")
            assertRight (baseRelease (BaseRef "v1.3.1-linux-rc.3")) >>= (@?= TagRelease (Tag "v1.3.1-linux-rc.3") "refs/tags/v1.3.1-linux-rc.3")
            assertRight (baseRelease (BasePinned "upstream/release/linux-v1.3.0" "9583b790" (Tag "v1.3.0")))
                >>= (@?= PinnedRelease (Tag "v1.3.0") "upstream/release/linux-v1.3.0" "9583b790")
        , testCase "a base that is no official Linux release is refused, naming it" $ do
            assertLeft (baseRelease (BaseRef "upstream/main")) >>= assertContains "release branch"
            assertLeft (baseRelease (BaseRef "v1.2.6-rc.1")) >>= assertContains "not an official Linux release"
            assertLeft (baseRelease (BaseRef "upstream/release/linux-v1.3")) >>= assertContains "not an official Linux release"
            assertLeft (baseRelease (BasePinned "upstream/release/linux-v1.3.0" "9583b790" (Tag "v1.2.9"))) >>= assertContains "v1.2.9 is not a v1.3.0"
            assertLeft (baseRelease (BasePinned "upstream/main" "9583b790" (Tag "v1.3.0"))) >>= assertContains "not an official Linux release branch"
        , testCase "play's merges: each first-parent commit a play merge" $ do
            merges <- assertRight $ playMerges play [([fullSha "1", fullSha "a"], "Merge upstream/main Into user01/play")]
            merges @?= [Merge "upstream/main" (fullSha "a")]
            assertLeft (playMerges play [([fullSha "1"], "a fix")]) >>= assertContains "not a play merge: a fix"
        , testCase "the list must be what play merged, each pin at the commit merged" $ do
            let merges = [Merge "upstream/main" (fullSha "a"), Merge "user01/lone" (fullSha "b")]
                listOf ls = PlayList {base = BaseRef "v1.2.6-linux", lines = ls}
            assertRight (matchList play (listOf [ListLine "upstream/main" (Just "aaaa"), ListLine "user01/lone" Nothing]) merges [Just (fullSha "a"), Nothing])
            assertLeft (matchList play (listOf [ListLine "upstream/main" (Just "aaaa"), ListLine "user01/lone" Nothing]) merges [Just (fullSha "c"), Nothing])
                >>= assertContains "not at the list's pin aaaa"
            assertLeft (matchList play (listOf [ListLine "upstream/main" Nothing]) merges [Nothing])
                >>= assertContains "the list (upstream/main) is not what"
        , testCase "names: ours say Linux even when the release's tag does not" $ do
            stamp <- assertRight $ mkStamp "20261208T035900Z"
            snapshotNames (Tag "v1.2.6-linux-rc.1") stamp
                @?= Names
                    { snapshot = BranchName "play-20261208T035900Z"
                    , tag = Tag "unofficial-v1.2.6-linux-rc.1.20261208T035900Z"
                    , zipName = "larp-unofficial-v1.2.6-linux-rc.1.20261208T035900Z-UPDATE.zip"
                    , title = "Update for v1.2.6-linux-rc.1 (unofficial build, 2026-12-08)"
                    }
            let v130 = snapshotNames (Tag "v1.3.0") stamp
            v130.tag @?= Tag "unofficial-v1.3.0-linux.20261208T035900Z"
            v130.title @?= "Update for v1.3.0 Linux (unofficial build, 2026-12-08)"
            mapM_ (\bad -> assertLeft (mkStamp bad) >>= assertContains "bad time") ["2026-12-08", "20261308T035900Z", "20261208T035900"]
        ]
  where
    play = fullSha "11"
