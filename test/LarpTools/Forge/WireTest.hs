{- | Decoding the forge's JSON: the fixtures (shaped like real replies, with
fields the tool ignores) decode to the expected values, and every
impossible or unknown value fails with the field named.
-}
module LarpTools.Forge.WireTest
    ( tests
    ) where

import Data.Aeson (Value, eitherDecode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser, parseEither)
import Data.List (isInfixOf)
import Data.Text (Text)
import Hedgehog (forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Aeson qualified as Aeson
import Hedgehog.Gen qualified as Gen

import LarpTools.Assert (assertLeft, assertRight)
import LarpTools.Fixture (fixtureFile)
import LarpTools.Forge.Pull (BranchHead (..), Head (..), PrState (..), PullRequest (..))
import LarpTools.Forge.Release (Asset (..), AssetName (..), Channel (..), Publication (..), Release (..))
import LarpTools.Forge.Review (Review (..), ReviewId (..), ReviewState (..), Reviewer (..))
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , LabelName (..)
    , Login (..)
    , Owner (..)
    , RepoName (..)
    , RepoRef (..)
    , Tag (..)
    , TeamName (..)
    , renderSha
    )
import LarpTools.Forge.Wire (decodePull, decodeRelease, decodeReview)


tests :: TestTree
tests =
    testGroup
        "Wire"
        [ testCase "a pull request from a branch" $ do
            pull <- decodeFile "pull-branch.json" decodePull
            pull.number @?= ForgeNumber 12
            pull.author @?= Login "author-a"
            pull.state @?= Open
            pull.baseRef @?= BranchName "main"
            (pull.locked, pull.mergeable) @?= (False, True)
            pull.requestedReviewers @?= [Login "reviewer-b"]
            pull.labels @?= [LabelName "cache:none", LabelName "review"]
            case pull.head of
                FromBranch h -> do
                    h.repo @?= RepoRef (Owner "author-a") (RepoName "game")
                    h.branch @?= BranchName "fix-exit-code"
                    renderSha h.sha @?= "4b250ee1167782a43c786007a7c2f1b1d223764e"
                other -> assertFailure $ "expected a branch head, got " <> show other
        , testCase "an imported pull request: frozen head, merged, null lists" $ do
            pull <- decodeFile "pull-import.json" decodePull
            pull.state @?= Merged
            pull.locked @?= True
            (pull.requestedReviewers, pull.labels) @?= ([], [])
            case pull.head of
                FrozenImport sha -> renderSha sha @?= "7c7c932f0000000000000000000000000000abcd"
                other -> assertFailure $ "expected a frozen import, got " <> show other
        , testCase "a head whose repository is gone" $ do
            value <- editFile "pull-branch.json" ["head"] $ \h -> KeyMap.insert "repo" Aeson.Null h
            pull <- assertRight $ parseEither decodePull value
            case pull.head of
                HeadRepoGone branch _ -> branch @?= BranchName "fix-exit-code"
                other -> assertFailure $ "expected a gone repository, got " <> show other
        , testCase "state and merged combine; open and merged is refused" $ do
            let withState s m = editFile "pull-branch.json" [] $ KeyMap.insert "state" s . KeyMap.insert "merged" (Aeson.Bool m)
            closed <- withState "closed" False
            assertRight (parseEither decodePull closed) >>= (@?= Closed) . (.state)
            bad <- withState "open" True
            failsNaming "open and merged" decodePull bad
            unknown <- withState "draft" False
            failsNaming "\"draft\"" decodePull unknown
        , testCase "a short commit id is refused" $ do
            value <- editFile "pull-branch.json" ["head"] $ KeyMap.insert "sha" "4b250ee1"
            failsNaming "4b250ee1" decodePull value
        , testCase "every review state and reviewer kind" $ do
            reviews <- decodeFile "reviews.json" $ Aeson.withArray "reviews" (traverse decodeReview . foldr (:) [])
            map (.state) reviews @?= [Commented, Approved, ChangesRequested, PendingReview, ReviewRequested]
            map (.reviewId) reviews @?= map ReviewId [6495 .. 6499]
            map (.reviewer) reviews
                @?= [ ByUser (Login "reviewer-b")
                    , ByUser (Login "reviewer-c")
                    , ByUser (Login "reviewer-b")
                    , ByUser (Login "author-a")
                    , ByTeam (TeamName "maintainers")
                    ]
            map (.stale) reviews @?= [False, True, False, False, False]
            map (.dismissed) reviews @?= [False, False, True, False, False]
            -- A bare request carries "" for its commit and no submission time.
            fmap renderSha . (.commit) <$> drop 3 reviews
                @?= [Just "4b250ee1167782a43c786007a7c2f1b1d223764e", Nothing]
            (.submittedAt) (reviews !! 3) @?= Nothing
        , testCase "an unknown review state is refused, naming it" $
            failsNaming "\"DISMISSED\"" decodeReview $
                object
                    [ "id" .= (1 :: Int)
                    , "user" .= object ["login" .= ("x" :: Text)]
                    , "state" .= ("DISMISSED" :: Text)
                    , "stale" .= False
                    , "dismissed" .= False
                    ]
        , testProperty "every review state decodes from its wire name" $ property $ do
            state <- forAll Gen.enumBounded
            let wire = case state of
                    Approved -> "APPROVED"
                    ChangesRequested -> "REQUEST_CHANGES"
                    Commented -> "COMMENT"
                    PendingReview -> "PENDING"
                    ReviewRequested -> "REQUEST_REVIEW" :: Text
                review =
                    object
                        [ "id" .= (1 :: Int)
                        , "user" .= object ["login" .= ("x" :: Text)]
                        , "state" .= wire
                        , "stale" .= False
                        , "dismissed" .= False
                        ]
            ((.state) <$> parseEither decodeReview review) === Right state
        , testCase "a release with its assets" $ do
            release <- decodeFile "release.json" decodeRelease
            release.tag @?= Tag "v1.3.1-linux-rc.3"
            (release.publication, release.channel) @?= (Published, PreRelease)
            map (.name) release.assets
                @?= [AssetName "SHA256SUMS.txt", AssetName "game-v1.3.1-linux-rc.3-linux-FULL.zip"]
            map (.size) release.assets @?= [307, 133659886]
        , testCase "draft and pre-release are independent" $ do
            value <- editFile "release.json" [] $ KeyMap.insert "draft" (Aeson.Bool True) . KeyMap.insert "prerelease" (Aeson.Bool False)
            release <- assertRight $ parseEither decodeRelease value
            (release.publication, release.channel) @?= (Draft, Stable)
        , testCase "a missing required field is refused, naming it" $ do
            value <- editFile "release.json" [] $ KeyMap.delete "tag_name"
            failsNaming "tag_name" decodeRelease value
        ]


-- | A fixture decoded with a decoder.
decodeFile :: FilePath -> (Value -> Parser a) -> IO a
decodeFile name decode = do
    value <- assertRight . eitherDecode =<< fixtureFile name
    assertRight $ parseEither decode value


-- | A fixture with one object inside it (at the key path) changed.
editFile :: FilePath -> [Aeson.Key] -> (Aeson.Object -> Aeson.Object) -> IO Value
editFile name keys change = do
    value <- assertRight . eitherDecode =<< fixtureFile name
    pure $ go keys value
  where
    go [] (Aeson.Object o) = Aeson.Object $ change o
    go (k : rest) (Aeson.Object o) = Aeson.Object $ maybe o (\v -> KeyMap.insert k (go rest v) o) $ KeyMap.lookup k o
    go _ other = other


-- | Decoding fails, and the message contains the fragment.
failsNaming :: (Show a) => String -> (Value -> Parser a) -> Value -> IO ()
failsNaming fragment decode value = do
    err <- assertLeft $ parseEither decode value
    if fragment `isInfixOf` err
        then pure ()
        else assertFailure $ "expected " <> show fragment <> " in " <> show err
