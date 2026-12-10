{- | The effects' real interpreters against a local server answer as their
fakes do for the same world, so tests written on the fakes hold for the
forge. Each case runs one program through both and compares.
-}
module LarpTools.Forge.EffectsTest
    ( tests
    ) where

import Data.Aeson (Value, eitherDecode)
import Data.Aeson.Types (Parser, parseEither)
import Effectful (Eff, runEff, (:>))
import Network.HTTP.Types (status200, status404)
import Network.Wai (Response)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map

import LarpTools.Assert (assertRight)
import LarpTools.Fake (World (..), emptyWorld, runLogCollect, runPullsFake, runReleasesFake, runReviewsFake)
import LarpTools.Fixture (Recorded (..), fixtureFile, jsonReply, testClient, withFixture)
import LarpTools.Forge.Effect.Pulls (Pulls, getPull, listPulls, runPullsHttp)
import LarpTools.Forge.Effect.Releases (Releases, getReleaseByTag, runReleasesHttp)
import LarpTools.Forge.Effect.Reviews (Reviews, listReviews, runReviewsHttp)
import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Pull (PullFilter (..), PullRequest)
import LarpTools.Forge.Release (Release)
import LarpTools.Forge.Review (Review)
import LarpTools.Forge.Types (ForgeNumber (..), Owner (..), RepoName (..), RepoRef (..), Tag (..))
import LarpTools.Forge.Wire (decodePull, decodeRelease, decodeReview)


tests :: TestTree
tests =
    testGroup
        "Effects"
        [ testCase "getPull: found, and missing as NotFound at the same path" $ do
            branch <- fixtureFile "pull-branch.json"
            pull <- decoded decodePull branch
            let world = emptyWorld {pulls = Map.fromList [(repo, [pull])]}
                handler r = pure $ case r.path of
                    ["api", "v1", "repos", "upstream", "game", "pulls", "12"] -> ok branch
                    _ -> missing
                program :: (Pulls :> es) => Eff es (Either ApiFailure PullRequest, Either ApiFailure PullRequest)
                program = (,) <$> getPull repo (ForgeNumber 12) <*> getPull repo (ForgeNumber 13)
            fake <- runEff $ runPullsFake world program
            real <- withFixture handler $ \port _ -> do
                client <- testClient port Nothing
                fst <$> runEff (runLogCollect $ runPullsHttp client program)
            real @?= fake
            fst fake @?= Right pull
        , testCase "listPulls: the forge's state filter matches the fake's" $ do
            openRaw <- fixtureFile "pull-branch.json"
            mergedRaw <- fixtureFile "pull-import.json"
            open <- decoded decodePull openRaw
            merged <- decoded decodePull mergedRaw
            let world = emptyWorld {pulls = Map.fromList [(repo, [open, merged])]}
                handler r
                    | "state=open" `BS.isInfixOf` r.query = pure $ listing [openRaw]
                    | "state=closed" `BS.isInfixOf` r.query = pure $ listing [mergedRaw]
                    | otherwise = pure $ listing [openRaw, mergedRaw]
                program :: (Pulls :> es) => Eff es [Either ApiFailure [PullRequest]]
                program = mapM (listPulls repo) [OnlyOpen, OnlyClosed, AnyState]
            fake <- runEff $ runPullsFake world program
            real <- withFixture handler $ \port _ -> do
                client <- testClient port Nothing
                fst <$> runEff (runLogCollect $ runPullsHttp client program)
            real @?= fake
            fake @?= [Right [open], Right [merged], Right [open, merged]]
        , testCase "listReviews: the same reviews in the same order" $ do
            raw <- fixtureFile "reviews.json"
            reviews <- decoded (Aeson.withArray "reviews" $ traverse decodeReview . foldr (:) []) raw
            let world = emptyWorld {reviews = Map.fromList [((repo, ForgeNumber 12), reviews)]}
                handler _ = pure $ jsonReply status200 [("x-total-count", "5")] raw
                program :: (Reviews :> es) => Eff es (Either ApiFailure [Review])
                program = listReviews repo (ForgeNumber 12)
            fake <- runEff $ runReviewsFake world program
            real <- withFixture handler $ \port _ -> do
                client <- testClient port Nothing
                fst <$> runEff (runLogCollect $ runReviewsHttp client program)
            real @?= fake
            fake @?= Right reviews
        , testCase "getReleaseByTag: found, and missing as NotFound at the same path" $ do
            raw <- fixtureFile "release.json"
            release <- decoded decodeRelease raw
            let world = emptyWorld {releases = Map.fromList [(repo, [release])]}
                handler r = pure $ case r.path of
                    ["api", "v1", "repos", "upstream", "game", "releases", "tags", "v1.3.1-linux-rc.3"] -> ok raw
                    _ -> missing
                program :: (Releases :> es) => Eff es (Either ApiFailure Release, Either ApiFailure Release)
                program =
                    (,)
                        <$> getReleaseByTag repo (Tag "v1.3.1-linux-rc.3")
                        <*> getReleaseByTag repo (Tag "v9")
            fake <- runEff $ runReleasesFake world program
            real <- withFixture handler $ \port _ -> do
                client <- testClient port Nothing
                fst <$> runEff (runLogCollect $ runReleasesHttp client program)
            real @?= fake
            fst fake @?= Right release
        ]
  where
    repo = RepoRef (Owner "upstream") (RepoName "game")


ok :: LBS.ByteString -> Response
ok = jsonReply status200 []


missing :: Response
missing = jsonReply status404 [] "{\"message\":\"not found\"}"


-- | A one-page listing of raw objects.
listing :: [LBS.ByteString] -> Response
listing raws =
    jsonReply status200 [("x-total-count", BC.pack $ show $ length raws)] $
        "[" <> LBS.intercalate "," raws <> "]"


decoded :: (Value -> Parser a) -> LBS.ByteString -> IO a
decoded decode raw = do
    value <- assertRight $ eitherDecode raw
    assertRight $ parseEither decode value
