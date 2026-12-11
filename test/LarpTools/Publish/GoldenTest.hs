{- | The 56d release (play 56d7c3ff on v1.3.1-linux-rc.3, published on
both hosts on 2026-12-10 by the orchestrator's publish-play.sh and
release-notes.py): its notes, BUILD.txt and INSTALL-UPDATE.txt,
regenerated from its recorded inputs, byte for byte. The facts are the
typed facts larp-tools gathers for that commit (the same for both
hosts); the rest is what the release recorded: the lead, the install
template, the inputs commit, larp.exe's and the zip's SHA-256, and the
base release's zip name.
-}
module LarpTools.Publish.GoldenTest
    ( tests
    ) where

import Data.Text (Text)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Assert (assertRight)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Types (Sha, mkSha, parseRepoRef)
import LarpTools.Publish.Facts (decodeFacts, retarget)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.Notes (Rendering (..), Testing (..), buildTxt, installText, notesBody)
import LarpTools.Publish.Numbers (mkNumberShift, noShift)
import LarpTools.Release.Sha256 (Sha256, parseSha256)


tests :: TestTree
tests =
    testGroup
        "Publish golden (the 56d release)"
        [ golden "exzotik" exzotik "e2ea98cb3100ef5671c7b413b72928d26e60669f" "DD765A38C23B57A94E2CE3A8DC6BD927D3842C3499ED72B3B9532EBFAFE9F894"
        , golden "gtahub" gtahub "a29569d008b4f7c2ad80e21455bd258975bc90af" "E3BFE172EB1C0E5D71B789EFFE1456B963BAD05952EBA7327F606E5959BA116C"
        ]
  where
    exzotik = Site {forge = Forgejo, web = "https://larp.exzotikfruit.com", upstream = repo "larpcity/larp", fork = repo "user01/larp", shift = noShift}
    gtahub =
        Site
            { forge = Forgejo
            , web = "https://git.gtahub.st"
            , upstream = repo "gamingwithhomie69/larpcity"
            , fork = repo "Lysergia/larpcity"
            , shift = either error id $ mkNumberShift 4065 1
            }
    repo = either (error . T.unpack) id . parseRepoRef


-- | One host's texts.
golden :: Text -> Site -> Text -> Text -> TestTree
golden host site commit zipSha =
    testCase (T.unpack host <> ": notes.md, BUILD.txt and INSTALL-UPDATE.txt, byte for byte") $ do
        facts <- BS.readFile "test/fixtures/publish-56d-facts.json" >>= either assertFailure pure . decodeFacts
        template <- text "publish-56d-INSTALL.md"
        lead <- text "publish-56d-lead.md"
        tip <- sha commit
        exe <- sha256 "7cce3034a1043560cf6d5b21e253cf1cf433e49ecccebb2666f5dcf488e11605"
        zipHash <- sha256 zipSha
        let rendering =
                Rendering
                    { site
                    , facts = retarget tip facts
                    , testing = Unplayed
                    , template
                    , zipName = "larp-unofficial-v1.3.1-linux-rc.3.20261210T053921Z-UPDATE.zip"
                    , exeSha = exe
                    , officialZip = "larp-v1.3.1-linux-rc.3-linux-UPDATE.zip"
                    , tester = Nothing
                    }
        body <- assertRight $ notesBody rendering (Just lead) zipHash
        same "notes.md" body =<< text ("publish-56d-" <> host <> "-notes.md")
        same "BUILD.txt" (buildTxt rendering) =<< text ("publish-56d-" <> host <> "-BUILD.txt")
        install <- assertRight $ installText rendering
        same "INSTALL-UPDATE.txt" install =<< text ("publish-56d-" <> host <> "-INSTALL-UPDATE.txt")
  where
    text name = TE.decodeUtf8 <$> BS.readFile ("test/fixtures/" <> T.unpack name)
    sha t = assertRight (mkSha t) :: IO Sha
    sha256 t = assertRight (parseSha256 t) :: IO Sha256
    -- The first line that differs, then the whole comparison.
    same what got want = do
        case [(n, g, w) | (n, g, w) <- zip3 [1 :: Int ..] (T.lines got <> repeat "<end>") (T.lines want), g /= w] of
            (n, g, w) : _ -> assertFailure $ what <> " line " <> show n <> ":\n  got:  " <> show g <> "\n  want: " <> show w
            [] -> pure ()
        got @?= want
