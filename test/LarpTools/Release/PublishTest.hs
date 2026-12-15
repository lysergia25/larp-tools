{- | @release create|update|verify@. The decisions (the create and update
gates, the read-back comparison, exit codes) are tested without fakes;
publish-play.sh's release tests are ported by name as scenarios on the
fake forge, disk and git history, with the new guards beside them; and a
create runs through the real interpreters on a local server, which checks
what was sent, that no write is retried, and that the read-back download
carries no token.
-}
module LarpTools.Release.PublishTest
    ( tests
    ) where

import Control.Concurrent.STM (atomically, newTVarIO, readTVarIO, writeTVar)
import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Effectful (Eff, runEff, runPureEff)
import Effectful.State.Static.Local (State)
import Hedgehog (forAll, property, (===))
import Network.HTTP.Types (status200, status201, status302, status404, status503)
import Network.Wai (responseLBS)
import Numeric.Natural (Natural)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Hedgehog.Gen qualified as Gen

import LarpTools.Assert (assertContains, assertLeft, assertPlainAscii, assertRight)
import LarpTools.Build (fullSha)
import LarpTools.Fake
    ( FakeCall (..)
    , World (..)
    , WriteQuirk (..)
    , assetUrl
    , emptyWorld
    , runDownloadsFake
    , runFake
    , runFilesFake
    , runGitFake
    , runLogCollect
    , runRefsFake
    , runReleaseWritesFake
    , runReleasesFake
    )
import LarpTools.Files (Files, runFilesIO)
import LarpTools.Fixture (Recorded (..), jsonReply, testClient, testToken, testTokenText, withFixtureOwnPort)
import LarpTools.Forge.Effect.Downloads (Downloads, runDownloadsHttp)
import LarpTools.Forge.Effect.Refs (Refs, runRefsHttp)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites, runReleaseWritesHttp)
import LarpTools.Forge.Effect.Releases (Releases, runReleasesHttp)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Release
    ( Asset (..)
    , AssetId (..)
    , AssetName (..)
    , Channel (..)
    , NewRelease (..)
    , Publication (..)
    , Release (..)
    , ReleaseEdit (..)
    , ReleaseId (..)
    )
import LarpTools.Forge.Types (BranchName (..), Login (..), Owner (..), RepoName (..), RepoRef (..), Sha, Tag (..), apiPath, mkBaseUrl, renderSha)
import LarpTools.Git (Git)
import LarpTools.Release.Publish
    ( CreateFacts (..)
    , CreateInput (..)
    , Expected (..)
    , GitFacts (..)
    , LocalZip (..)
    , Mismatch (..)
    , Observed (..)
    , Outcome (..)
    , RefFacts (..)
    , ReleaseError (..)
    , UpdateInput (..)
    , UpdatePlan (..)
    , Wanted (..)
    , Written (..)
    , compareRelease
    , describeReleaseError
    , normalizeNotes
    , planCreate
    , planUpdate
    , planUpdateRefs
    , releaseCreate
    , releaseExitCode
    , releaseUpdate
    , releaseVerify
    , renderReleaseOutcome
    )
import LarpTools.Release.Sha256 (sha256Strict)


tests :: TestTree
tests =
    testGroup
        "Release.Publish"
        [ decisions
        , createScenarios
        , updateScenarios
        , verifyScenarios
        , printed
        , viaServer
        ]


-- | What each command prints, done or refused, is printable ASCII.
printed :: TestTree
printed =
    testCase "release create, update and verify print printable ASCII, done or refused" $ do
        forgeUrl <- assertRight $ mkBaseUrl "https://forge.test"
        let (created, world, _) = runCreate before createInput
            (refused, _, _) = runCreate world createInput
            (verified, _, _) = run world $ releaseVerify $ wantedFor first'
        later <- released
        let (updated, _, _) = runUpdate later $ updateInput second'
        failure <- assertLeft refused
        mapM_ (assertPlainAscii . renderReleaseOutcome forgeUrl ourFork) =<< mapM assertRight [created, verified, updated]
        assertPlainAscii $ describeReleaseError ourFork theTag failure


-- * The fixture: our ourFork, a snapshot branch, a zip and notes


ourFork :: RepoRef
ourFork = RepoRef (Owner "owner") (RepoName "game")


theTag :: Tag
theTag = Tag "unofficial-v9.1.0-linux.20261208T035900Z"


snapshot :: BranchName
snapshot = BranchName "play-20261208T035900Z"


zipName :: Text
zipName = "larp-unofficial-v9.1.0-linux.20261208T035900Z-UPDATE.zip"


zipPath :: FilePath
zipPath = "/out/" <> T.unpack zipName


zipBytes, newZipBytes :: ByteString
zipBytes = "the update zip"
newZipBytes = "the rebuilt update zip"


notes :: Text
notes = "## The release\n\nWhat changed.\n"


-- | The inputs commit, the release's first; then an update's commit on
-- it (same tree outside the inputs), one that changed play, and one off
-- the branch.
first', second', changed, sibling, base :: Sha
base = fullSha "0000ba5e"
first' = fullSha "00001111"
second' = fullSha "00002222"
changed = fullSha "00003333"
sibling = fullSha "00004444"


-- | The release's title.
theTitle :: Text
theTitle = "Update for v9.1.0 Linux (unofficial build, 2026-12-08)"


wantedFor :: Sha -> Wanted
wantedFor commit = wantedWith commit notes zipPath


-- | 'wanted' with another body and zip path.
wantedWith :: Sha -> Text -> FilePath -> Wanted
wantedWith commit body zipFile =
    Wanted
        { fork = ourFork
        , author = Login "owner"
        , tag = theTag
        , title = theTitle
        , body
        , zipFile
        , commit
        }


createInput :: CreateInput
createInput = CreateInput {wanted = wantedFor first', branch = snapshot}


updateInput :: Sha -> UpdateInput
updateInput commit =
    UpdateInput
        { wanted = wantedWith commit (notes <> "\nUpdated.\n") zipPath
        , branch = snapshot
        , repoDir = "/repo"
        , inputsDir = ".github/ourFork-release"
        , expectedId = Nothing
        }


-- | Before the release: the branch pushed at the inputs commit, the zip on
-- disk, the git history, and a decoy release (another tag, older).
before :: World
before =
    emptyWorld
        { user = Right $ Login "owner"
        , branches = Map.fromList [((ourFork, snapshot), first'), ((ourFork, BranchName "main"), base)]
        , releases = Map.fromList [(ourFork, [decoy])]
        , tags = Map.fromList [((ourFork, decoy.tag), base)]
        , files = Map.fromList [(zipPath, zipBytes)]
        , dirs = Set.fromList ["/out"]
        , commits =
            Map.fromList
                [ (base, ([], "base tree"))
                , (first', ([base], "play tree"))
                , (second', ([first'], "play tree"))
                , (changed, ([second'], "changed tree"))
                , (sibling, ([base], "play tree"))
                ]
        }


decoy :: Release
decoy = rel 3 (Tag "unofficial-v9.0.0-linux.20261101T000000Z") "An older release" "old" []


-- | A published, stable release of ours.
rel :: Natural -> Tag -> Text -> Text -> [Asset] -> Release
rel i tag title body = relFlags i tag title body (Login "owner") Published Stable


-- | 'rel' with every field.
relFlags :: Natural -> Tag -> Text -> Text -> Login -> Publication -> Channel -> [Asset] -> Release
relFlags i tag title body author publication channel assets =
    Release {releaseId = ReleaseId i, tag, target = "play", title, body, author, publication, channel, assets}


-- | An asset.
assetOf :: Natural -> Text -> Natural -> Asset
assetOf i n size = Asset {assetId = AssetId i, name = AssetName n, size, download = "https://forge.test/a/" <> T.pack (show i)}


-- | The world after a create, ready for an update: the new zip on disk,
-- the branch moved on to the second inputs commit.
released :: IO World
released = do
    let (result, world, _) = runCreate before createInput
    void $ assertRight result
    pure world {files = Map.insert zipPath newZipBytes world.files, branches = Map.insert (ourFork, snapshot) second' world.branches}


type Stack = '[ReleaseWrites, Releases, Refs, Downloads, Files, Git, State World, State [FakeCall]]


run :: World -> Eff Stack a -> (a, World, [FakeCall])
run world = runPureEff . runFake world . runGitFake . runFilesFake . runDownloadsFake . runRefsFake . runReleasesFake . runReleaseWritesFake


runCreate :: World -> CreateInput -> (Either ReleaseError Outcome, World, [FakeCall])
runCreate world = run world . releaseCreate


runUpdate :: World -> UpdateInput -> (Either ReleaseError Outcome, World, [FakeCall])
runUpdate world = run world . releaseUpdate


-- | The write calls, in order.
writes :: [FakeCall] -> [FakeCall]
writes = filter $ \case
    CreatedRelease _ -> True
    UploadedAsset _ _ -> True
    DeletedAsset _ _ -> True
    EditedRelease _ _ -> True
    _ -> False


ours :: World -> Maybe Release
ours world = case filter ((== theTag) . (.tag)) $ Map.findWithDefault [] ourFork world.releases of
    r : _ -> Just r
    [] -> Nothing


-- * Decisions


decisions :: TestTree
decisions =
    testGroup
        "decisions"
        [ testCase "planCreate: nothing of the name yet and the branch at the commit: the release to create" $
            planCreate createInput (CreateFacts Nothing Nothing (Just first'))
                @?= Right NewRelease {tag = theTag, target = snapshot, title = theTitle, body = notes, channel = Stable}
        , testCase "planCreate refuses a release or tag of the name, and a branch missing or elsewhere" $ do
            planCreate createInput (CreateFacts (Just decoy) Nothing (Just first')) @?= Left (ReleaseExists decoy.releaseId)
            planCreate createInput (CreateFacts Nothing (Just base) (Just first')) @?= Left (TagExists base)
            planCreate createInput (CreateFacts Nothing Nothing Nothing) @?= Left (BranchMissing snapshot)
            planCreate createInput (CreateFacts Nothing Nothing (Just base)) @?= Left (BranchNotAt snapshot base first')
        , testCase "planUpdateRefs: the release, the tag's commit; or which of them is missing or moved" $ do
            let i = updateInput second'
                ok = RefFacts (Just decoy) (Just first') (Just second')
            planUpdateRefs i ok @?= Right (decoy, first')
            planUpdateRefs i (RefFacts Nothing (Just first') (Just second')) @?= Left NoRelease
            planUpdateRefs i (RefFacts (Just decoy) Nothing (Just second')) @?= Left NoTag
            planUpdateRefs i (RefFacts (Just decoy) (Just first') Nothing) @?= Left (BranchMissing snapshot)
            planUpdateRefs i (RefFacts (Just decoy) (Just first') (Just first')) @?= Left (BranchNotAt snapshot first' second')
            planUpdateRefs i {expectedId = Just $ ReleaseId 9} ok @?= Left (NotTheRelease (ReleaseId 9) decoy.releaseId)
            planUpdateRefs i {expectedId = Just decoy.releaseId} ok @?= Right (decoy, first')
        , testCase "planUpdate: an ancestor with play unchanged: replace every asset, the title and the body" $ do
            let i = updateInput second'
                withAssets = decoy {assets = [assetOf 1 zipName 1, assetOf 2 zipName 1]}
            planUpdate i withAssets first' (GitFacts True True)
                @?= Right
                    UpdatePlan
                        { releaseId = decoy.releaseId
                        , tagCommit = first'
                        , oldAssets = [AssetId 1, AssetId 2]
                        , edit = ReleaseEdit {title = i.wanted.title, body = i.wanted.body}
                        }
            planUpdate i withAssets first' (GitFacts False True) @?= Left (NotAnAncestor first' second')
            planUpdate i withAssets first' (GitFacts True False) @?= Left (PlayChanged first' second')
        , testCase "compareRelease: as planned is no mismatch" $
            compareRelease expected observed @?= []
        , testProperty "compareRelease names exactly the one thing changed" $ property $ do
            (change, mismatch) <-
                forAll $
                    Gen.element
                        [ ("tag" :: Text, TagIs $ Tag "other")
                        , ("title", TitleIs "other")
                        , ("body", BodyDiffers)
                        , ("author", AuthorIs $ Login "someone")
                        , ("draft", IsDraft)
                        , ("pre", IsPreRelease)
                        , ("assets", AssetsAre [(AssetName zipName, 1), (AssetName "extra.zip", 2)] (AssetName zipName, 1))
                        , ("size", AssetsAre [(AssetName zipName, 99)] (AssetName zipName, 1))
                        , ("download", DownloadIs $ sha256Strict "other")
                        , ("latest", NotLatest $ Just $ Tag "other")
                        , ("no-latest", NotLatest Nothing)
                        , ("tag-commit", TagAt base)
                        ]
            compareRelease (expectedFor change) (observedWith change) === [mismatch]
        , testCase "normalizeNotes: CRLF and trailing white space do not count; other changes do" $ do
            normalizeNotes "a\r\nb\r\n\r\n  " @?= normalizeNotes "a\nb\n"
            (normalizeNotes "a\nb" == normalizeNotes "a\nc") @?= False
        , testCase "exit codes: 1 nothing written, 3 refused, 5 written and not as planned" $ do
            map
                releaseExitCode
                [ Unreadable $ NotFound $ apiPath ["x"]
                , ReadBackDiffers Unwritten [BodyDiffers]
                , TagExists base
                , PlayChanged base first'
                , CreateFailed $ ServerError (apiPath ["x"]) 500
                , ReadBackDiffers (Written $ ReleaseId 7) [BodyDiffers]
                , ReadBackDiffers (Changed $ ReleaseId 7) [BodyDiffers]
                , DeleteFailed (ReleaseId 7) (AssetId 2) (AssetId 1) [AssetId 1] (ServerError (apiPath ["x"]) 500)
                ]
                @?= [1, 1, 3, 3, 5, 5, 5, 5]
        ]
  where
    local = LocalZip {name = AssetName zipName, size = 1, sha = sha256Strict "zip"}
    expected = Expected {tag = theTag, title = "T", body = "B", author = Login "owner", asset = local, tagCommit = first'}
    readBack r = Observed {release = r, downloaded = Just $ sha256Strict "zip", latest = Just theTag, tagCommit = first'}
    asIs = rel 7 theTag "T" "B\r\n" [assetOf 1 zipName 1]
    observed = readBack asIs
    expectedFor _ = expected
    observedWith = \case
        "tag" -> (readBack $ rel 7 (Tag "other") "T" "B" [assetOf 1 zipName 1]) {latest = Just theTag}
        "title" -> readBack $ rel 7 theTag "other" "B" [assetOf 1 zipName 1]
        "body" -> readBack $ rel 7 theTag "T" "B, changed" [assetOf 1 zipName 1]
        "author" -> readBack $ relFlags 7 theTag "T" "B" (Login "someone") Published Stable [assetOf 1 zipName 1]
        "draft" -> readBack $ relFlags 7 theTag "T" "B" (Login "owner") Draft Stable [assetOf 1 zipName 1]
        "pre" -> readBack $ relFlags 7 theTag "T" "B" (Login "owner") Published PreRelease [assetOf 1 zipName 1]
        "assets" -> (readBack $ rel 7 theTag "T" "B" [assetOf 1 zipName 1, assetOf 2 "extra.zip" 2]) {downloaded = Nothing}
        "size" -> readBack $ rel 7 theTag "T" "B" [assetOf 1 zipName 99]
        "download" -> observed {downloaded = Just $ sha256Strict "other"}
        "latest" -> observed {latest = Just $ Tag "other"}
        "no-latest" -> observed {latest = Nothing}
        "tag-commit" -> Observed {release = asIs, downloaded = Just $ sha256Strict "zip", latest = Just theTag, tagCommit = base}
        _ -> observed


-- * create


createScenarios :: TestTree
createScenarios =
    testGroup
        "create"
        [ testCase "publish-release-publish: create on the branch, upload, read back; one write each" $ do
            let (result, after, calls) = runCreate before createInput
            outcome <- assertRight result
            case outcome of
                Created r -> (r.tag, r.target, r.publication, r.channel, map (.name) r.assets) @?= (theTag, snapshot.unBranchName, Published, Stable, [AssetName zipName])
                other -> fail $ show other
            Map.lookup (ourFork, theTag) after.tags @?= Just first'
            map label (writes calls) @?= ["create", "upload"]
            [() | Downloaded u <- calls, u == assetUrl ourFork theTag (AssetName zipName)] @?= [()]
            [() | GotLatestRelease <- calls] @?= [()]
        , testCase "publish-release-needs-push: the branch missing or elsewhere: refused, nothing written" $ do
            let (missing, _, c1) = runCreate before {branches = Map.empty} createInput
                (elsewhere, _, c2) = runCreate before {branches = Map.fromList [((ourFork, snapshot), base)]} createInput
            missing @?= Left (BranchMissing snapshot)
            elsewhere @?= Left (BranchNotAt snapshot base first')
            writes (c1 <> c2) @?= []
            either releaseExitCode (const 0) missing @?= 3
        , testCase "publish-release-refuses-existing-tag: a tag of the name: refused before any write" $ do
            let (result, _, calls) = runCreate before {tags = Map.insert (ourFork, theTag) base before.tags} createInput
            result @?= Left (TagExists base)
            writes calls @?= []
        , testCase "a release of the name already: refused before any write" $ do
            let (_, world, _) = runCreate before createInput
                (again, _, calls) = runCreate world {tags = Map.delete (ourFork, theTag) world.tags} createInput
            case again of
                Left (ReleaseExists _) -> pure ()
                other -> fail $ show other
            writes calls @?= []
        , testCase "publish-readback-mismatch: the body read back differs: exit 5, the release named, nothing deleted" $ do
            let (result, _, calls) = runCreate before {quirks = [StoreReleaseBodyAs "changed"]} createInput
            failure <- assertLeft result
            case failure of
                ReadBackDiffers (Written _) [BodyDiffers] -> pure ()
                other -> fail $ show other
            releaseExitCode failure @?= 5
            assertContains "exists on owner/game: clean it up by hand; nothing was deleted" $ describeReleaseError ourFork theTag failure
            [() | DeletedAsset _ _ <- calls] @?= []
        , testCase "publish-readback-asset-sha: the downloaded asset is not the zip: DownloadIs" $ do
            let (result, _, _) = runCreate before {quirks = [CorruptUploads "corrupt"]} createInput
            failure <- assertLeft result
            case failure of
                ReadBackDiffers (Written _) [DownloadIs sha] -> sha @?= sha256Strict (zipBytes <> "corrupt")
                other -> fail $ show other
            assertContains "the downloaded asset's SHA-256" $ describeReleaseError ourFork theTag failure
        , testCase "publish-upload-failure-no-retry: the upload fails: one create, one upload, the release named" $ do
            let failing = \case
                    UploadedAsset _ _ -> Just $ ServerError (apiPath ["upload"]) 500
                    _ -> Nothing
                (result, _, calls) = runCreate before {failOn = failing} createInput
            failure <- assertLeft result
            case failure of
                UploadFailed _ n _ -> n @?= AssetName zipName
                other -> fail $ show other
            map label (writes calls) @?= ["create", "upload"]
            assertContains ("uploading " <> zipName <> " failed") $ describeReleaseError ourFork theTag failure
            assertContains "release 7 (" $ describeReleaseError ourFork theTag failure
        , testCase "publish-create-failure-no-retry: the create fails: one create, no upload, exit 5" $ do
            let failing = \case
                    CreatedRelease _ -> Just $ ServerError (apiPath ["create"]) 500
                    _ -> Nothing
                (result, _, calls) = runCreate before {failOn = failing} createInput
            failure <- assertLeft result
            map label (writes calls) @?= ["create"]
            releaseExitCode failure @?= 5
            assertContains "creating the release failed" $ describeReleaseError ourFork theTag failure
        , testCase "made by another account: the read-back says so" $ do
            let (result, _, _) = runCreate before {user = Right $ Login "someone"} createInput
            failure <- assertLeft result
            case failure of
                ReadBackDiffers _ [AuthorIs who] -> who @?= Login "someone"
                other -> fail $ show other
        , testCase "a missing zip stops the run before any request" $ do
            let (result, _, calls) = runCreate before {files = Map.empty} createInput
            either releaseExitCode (const 0) result @?= 1
            calls @?= []
        ]


-- * update


updateScenarios :: TestTree
updateScenarios =
    testGroup
        "update"
        [ testCase "publish-update: the new zip uploaded, the old deleted, title and body replaced; the tag stays" $ do
            world <- released
            let (result, after, calls) = runUpdate world $ updateInput second'
            outcome <- assertRight result
            r <- maybe (fail "no release") pure $ ours after
            case outcome of
                Updated got added old -> (got.releaseId, [added], old) @?= (r.releaseId, map (.assetId) r.assets, [AssetId 1])
                other -> fail $ show other
            map label (writes calls) @?= ["upload", "delete", "edit"]
            r.body @?= notes <> "\nUpdated.\n"
            Map.lookup (ourFork, theTag) after.tags @?= Just first'
            Map.lookup (assetUrl ourFork theTag $ AssetName zipName) after.downloads @?= Just newZipBytes
        , testCase "publish-update (tag-off-branch): the tag's commit not an ancestor: refused, nothing written" $ do
            world <- released
            let (result, _, calls) = runUpdate world {tags = Map.insert (ourFork, theTag) sibling world.tags} $ updateInput second'
            result @?= Left (NotAnAncestor sibling second')
            writes calls @?= []
        , testCase "publish-update (play-changed): the trees differ outside the inputs: refused" $ do
            world <- released
            let (result, _, calls) = runUpdate world {branches = Map.insert (ourFork, snapshot) changed world.branches} $ updateInput changed
            result @?= Left (PlayChanged first' changed)
            writes calls @?= []
        , testCase "publish-update (no-release, release-needs-push): no release; the branch not at the commit" $ do
            world <- released
            let (none, _, _) = runUpdate world {releases = Map.empty} $ updateInput second'
                (unpushed, _, calls) = runUpdate world {branches = Map.insert (ourFork, snapshot) first' world.branches} $ updateInput second'
            none @?= Left NoRelease
            unpushed @?= Left (BranchNotAt snapshot first' second')
            writes calls @?= []
        , testCase "--release-id: another release of the tag is refused; the same one goes ahead (control)" $ do
            world <- released
            let rid = maybe (ReleaseId 0) (.releaseId) $ ours world
                (other, _, _) = runUpdate world (updateInput second') {expectedId = Just $ ReleaseId 99}
                (same, _, _) = runUpdate world (updateInput second') {expectedId = Just rid}
            other @?= Left (NotTheRelease (ReleaseId 99) rid)
            void $ assertRight same
        , testCase "a commit git does not have: unreadable, exit 1, nothing written" $ do
            world <- released
            let (result, _, calls) = runUpdate world {commits = Map.delete first' world.commits} $ updateInput second'
            either releaseExitCode (const 0) result @?= 1
            writes calls @?= []
        , testCase "publish-update-failures (upload): unchanged, no delete or edit" $ do
            world <- released
            let (result, after, calls) = runUpdate world {failOn = failing "upload"} $ updateInput second'
            failure <- assertLeft result
            assertContains "is unchanged" $ describeReleaseError ourFork theTag failure
            map label (writes calls) @?= ["upload"]
            (.body) <$> ours after @?= Just notes
        , testCase "publish-update-failures (delete): the new and remaining assets named, no edit" $ do
            world <- released
            let (result, _, calls) = runUpdate world {failOn = failing "delete"} $ updateInput second'
            failure <- assertLeft result
            case failure of
                DeleteFailed _ added failed left _ -> (failed, left, added /= failed) @?= (AssetId 1, [AssetId 1], True)
                other -> fail $ show other
            assertContains "deleting the old asset 1 failed" $ describeReleaseError ourFork theTag failure
            assertContains "is partly updated (new asset " $ describeReleaseError ourFork theTag failure
            map label (writes calls) @?= ["upload", "delete"]
        , testCase "publish-update-failures (patch): the assets replaced, the title and body not" $ do
            world <- released
            let (result, _, calls) = runUpdate world {failOn = failing "edit"} $ updateInput second'
            failure <- assertLeft result
            assertContains "replacing the title and body failed" $ describeReleaseError ourFork theTag failure
            releaseExitCode failure @?= 5
            map label (writes calls) @?= ["upload", "delete", "edit"]
        , testCase "every old asset is deleted, the new one kept" $ do
            world <- released
            let extra = world {releases = Map.adjust (map addOld) ourFork world.releases}
                addOld r = if r.tag == theTag then r {assets = r.assets <> [assetOf 50 "notes.txt" 1]} else r
                (result, after, calls) = runUpdate extra $ updateInput second'
            void $ assertRight result
            [a | DeletedAsset _ a <- calls] @?= [AssetId 1, AssetId 50]
            map (.name) . (.assets) <$> ours after @?= Just [AssetName zipName]
        ]
  where
    failing :: Text -> FakeCall -> Maybe ApiFailure
    failing which call = case (which, call) of
        ("upload", UploadedAsset _ _) -> Just boom
        ("delete", DeletedAsset _ _) -> Just boom
        ("edit", EditedRelease _ _) -> Just boom
        _ -> Nothing
    boom = ServerError (apiPath ["x"]) 500


-- * verify


verifyScenarios :: TestTree
verifyScenarios =
    testGroup
        "verify"
        [ testCase "a release as made reads back as expected, with reads only" $ do
            let (_, world, _) = runCreate before createInput
                (result, _, calls) = run world $ releaseVerify $ wantedFor first'
            outcome <- assertRight result
            case outcome of
                Verified r -> r.tag @?= theTag
                other -> fail $ show other
            writes calls @?= []
        , testCase "a different zip, a newer Latest or another tag commit: exit 1, listed" $ do
            let (_, world, _) = runCreate before createInput
                newer = rel 900 (Tag "newer") "newer" "" []
                changedWorld = world {files = Map.insert zipPath "another zip" world.files, releases = Map.adjust (<> [newer]) ourFork world.releases}
                (result, _, _) = run changedWorld $ releaseVerify $ wantedFor second'
            failure <- assertLeft result
            case failure of
                ReadBackDiffers Unwritten ms -> ms @?= [AssetsAre [(AssetName zipName, fromIntegral $ BS.length zipBytes)] (AssetName zipName, 11), DownloadIs (sha256Strict zipBytes), NotLatest (Just $ Tag "newer"), TagAt first']
                other -> fail $ show other
            releaseExitCode failure @?= 1
        ]


label :: FakeCall -> Text
label = \case
    CreatedRelease _ -> "create"
    UploadedAsset _ _ -> "upload"
    DeletedAsset _ _ -> "delete"
    EditedRelease _ _ -> "edit"
    other -> T.pack $ show other


-- * The real interpreters


-- | A small Forgejo: the release appears on create, the asset on upload;
-- the asset's URL redirects to a storage path on the same server.
viaServer :: TestTree
viaServer =
    testGroup
        "via a local forge"
        [ testCase "create: the payload, a multipart upload, read back; the token on API calls only" $ do
            (outcome, seen) <- serverRun False
            void $ assertRight outcome
            let posts = [r | r <- seen, r.method == "POST"]
            map (.path) posts @?= [["api", "v1", "repos", "owner", "game", "releases"], ["api", "v1", "repos", "owner", "game", "releases", "7", "assets"]]
            (create, upload) <- case posts of
                [a, b] -> pure (a, b)
                other -> fail $ show other
            payload <- assertRight $ Aeson.eitherDecode @Aeson.Value create.body
            case payload of
                Aeson.Object o -> do
                    KeyMap.lookup "draft" o @?= Just (Aeson.Bool False)
                    KeyMap.lookup "prerelease" o @?= Just (Aeson.Bool False)
                    KeyMap.lookup "target_commitish" o @?= Just (Aeson.String snapshot.unBranchName)
                    KeyMap.lookup "tag_name" o @?= Just (Aeson.String theTag.unTag)
                    KeyMap.lookup "body" o @?= Just (Aeson.String notes)
                other -> fail $ show other
            (upload.query, "multipart/form-data" `BS.isPrefixOf` header "Content-Type" upload) @?= ("?name=" <> TE.encodeUtf8 zipName, True)
            BS.isInfixOf ("filename=\"" <> TE.encodeUtf8 zipName <> "\"") (LBS.toStrict upload.body) @?= True
            BS.isInfixOf zipBytes (LBS.toStrict upload.body) @?= True
            let api = [r | r <- seen, take 2 r.path == ["api", "v1"]]
                downloads = [r | r <- seen, take 2 r.path /= ["api", "v1"]]
            all hasToken api @?= True
            (length downloads, any hasToken downloads) @?= (2, False)
        , testCase "a create answered 503 (which a read would retry) is not retried" $ do
            (outcome, seen) <- serverRun True
            failure <- assertLeft outcome
            releaseExitCode failure @?= 5
            length [r | r <- seen, r.method == "POST"] @?= 1
        ]
  where
    hasToken r = any (\(k, v) -> k == "Authorization" && TE.encodeUtf8 testTokenText `BS.isInfixOf` v) r.headers
    header name r = fromMaybe "" $ lookup name r.headers


-- | Run a create against the local forge; whether the create answers 500.
serverRun :: Bool -> IO (Either ReleaseError Outcome, [Recorded])
serverRun createFails = do
    state <- newTVarIO (False, False)
    withSystemTempDirectory "release" $ \dir -> do
        let zipFile = dir </> T.unpack zipName
        BS.writeFile zipFile zipBytes
        let handler port r = do
                (created, uploaded) <- readTVarIO state
                let repo rest = ["api", "v1", "repos", "owner", "game"] <> rest
                    release = releaseJson port uploaded
                case (r.method, r.path) of
                    ("GET", p) | p == repo ["releases", "tags", theTag.unTag] -> pure $ if created then ok release else missing
                    ("GET", p) | p == repo ["tags", theTag.unTag] -> pure $ if created then ok (commitJson "sha") else missing
                    ("GET", p) | p == repo ["branches", snapshot.unBranchName] -> pure $ ok $ Aeson.object ["commit" Aeson..= Aeson.object ["id" Aeson..= renderSha first']]
                    ("GET", p) | p == repo ["releases", "latest"] -> pure $ if created then ok release else missing
                    ("POST", p)
                        | p == repo ["releases"] ->
                            if createFails
                                then pure $ jsonReply status503 [] "{\"message\":\"busy\"}"
                                else atomically (writeTVar state (True, False)) >> pure (jsonReply status201 [] $ Aeson.encode $ releaseJson port False)
                    ("POST", p)
                        | p == repo ["releases", "7", "assets"] ->
                            atomically (writeTVar state (True, True)) >> pure (jsonReply status201 [] $ Aeson.encode $ assetJson port)
                    ("GET", ["dl", _]) -> pure $ responseLBS status302 [("Location", BC.pack $ "http://127.0.0.1:" <> show port <> "/store/z")] ""
                    ("GET", ["store", "z"]) -> pure $ responseLBS status200 [] $ LBS.fromStrict zipBytes
                    _ -> pure missing
            ok = jsonReply status200 [] . Aeson.encode
            missing = jsonReply status404 [] "{\"message\":\"not found\"}"
            commitJson field = Aeson.object ["commit" Aeson..= Aeson.object [field Aeson..= renderSha first']]
        withFixtureOwnPort handler $ \port seen -> do
            client <- testClient port (Just testToken)
            (outcome, _) <-
                runEff
                    . runLogCollect
                    . runReleasesHttp client
                    . runRefsHttp client
                    . runDownloadsHttp client
                    . runFilesIO
                    . runReleaseWritesHttp client
                    $ releaseCreate CreateInput {wanted = wantedWith first' notes zipFile, branch = snapshot}
            (outcome,) <$> seen
  where
    releaseJson port uploaded =
        Aeson.object
            [ "id" Aeson..= (7 :: Int)
            , "tag_name" Aeson..= theTag.unTag
            , "target_commitish" Aeson..= snapshot.unBranchName
            , "name" Aeson..= theTitle
            , "body" Aeson..= T.replace "\n" "\r\n" notes
            , "author" Aeson..= Aeson.object ["login" Aeson..= ("owner" :: Text)]
            , "draft" Aeson..= False
            , "prerelease" Aeson..= False
            , "assets" Aeson..= [assetJson port | uploaded]
            ]
    assetJson port =
        Aeson.object
            [ "id" Aeson..= (11 :: Int)
            , "name" Aeson..= zipName
            , "size" Aeson..= BS.length zipBytes
            , "browser_download_url" Aeson..= ("http://127.0.0.1:" <> T.pack (show port) <> "/dl/" <> zipName)
            ]
