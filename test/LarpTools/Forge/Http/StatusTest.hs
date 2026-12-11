{- | Classifying replies: the challenge is found by its header alone and by
its page alone, before the status; the forge's own 403 stays 'Forbidden'.
-}
module LarpTools.Forge.Http.StatusTest
    ( tests
    ) where

import Data.Time (UTCTime (..), fromGregorian)
import Hedgehog (forAll, property, (===))
import Network.HTTP.Types (ResponseHeaders, hContentType)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Fixture (fixtureFile)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Http.Status (Reply (..), classify)
import LarpTools.Forge.Types (HostId (..), apiPath)


tests :: TestTree
tests =
    testGroup
        "Status"
        [ testCase "the cf-mitigated header alone is a challenge" $
            judge (Reply 403 (mitigated <> json) "{\"message\":\"x\"}") @?= Just blocked
        , testCase "a challenge page alone (no header) is a challenge" $ do
            page <- fixtureFile "challenge.html"
            judge (Reply 403 html page) @?= Just blocked
        , testCase "the forge's JSON 403 is Forbidden with its message" $
            judge (Reply 403 json "{\"message\":\"repo is locked\"}") @?= Just (Forbidden path "repo is locked")
        , testCase "an HTML error page without the markers is not a challenge" $
            judge (Reply 502 html "<html><body>Bad gateway</body></html>") @?= Just (ServerError path 502)
        , testCase "each status maps to its failure" $ do
            judge (Reply 401 json "{}") @?= Just (Unauthorized path)
            judge (Reply 404 json "{}") @?= Just (NotFound path)
            judge (Reply 409 json "{\"message\":\"taken\"}") @?= Just (Rejected path 409 "taken")
            judge (Reply 422 json "{\"message\":\"bad\"}") @?= Just (Rejected path 422 "bad")
            judge (Reply 503 json "{}") @?= Just (ServerError path 503)
            judge (Reply 302 [("location", "https://elsewhere.test/")] "") @?= Just (UnexpectedStatus path 302)
        , testProperty "the header is a challenge whatever the status" $ property $ do
            status <- forAll $ Gen.int $ Range.linear 100 599
            judge (Reply status mitigated "") === Just blocked
        , testProperty "a success without a challenge is no failure" $ property $ do
            status <- forAll $ Gen.int $ Range.linear 200 299
            judge (Reply status json "[]") === Nothing
        ]
  where
    host = HostId "h"
    path = apiPath ["version"]
    blocked = ChallengeBlocked host
    judge = classify clockNow host path
    clockNow = UTCTime (fromGregorian 2026 12 11) 0


mitigated :: ResponseHeaders
mitigated = [("cf-mitigated", "challenge")]


json :: ResponseHeaders
json = [(hContentType, "application/json;charset=utf-8")]


html :: ResponseHeaders
html = [(hContentType, "text/html; charset=UTF-8")]
