{- | @fetch-base@. The asset and checksum plans are tested without fakes;
install-play.sh's base-download tests are ported by name as scenarios on
the fake forge and disk, with the new guards beside them; and one fetch
runs through the real interpreters on two local servers (the forge, and
the storage host its downloads redirect to), which check that downloads
never carry the token.
-}
module LarpTools.Release.FetchBaseTest
    ( tests
    ) where

import Control.Monad (void)
import Data.ByteString (ByteString)
import Data.List (sort)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Effectful (Eff, runEff, runPureEff)
import Effectful.State.Static.Local (State)
import Network.HTTP.Types (status200, status302, status404)
import Network.Wai (responseLBS)
import System.Directory (listDirectory)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))

import Data.Aeson qualified as Aeson
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Assert (assertContains, assertLeft, assertPlainAscii, assertRight)
import LarpTools.Build (upstream)
import LarpTools.Fake
    ( FakeCall (..)
    , World (..)
    , emptyWorld
    , runDownloadsFake
    , runFake
    , runFilesFake
    , runLogCollect
    , runReleasesFake
    )
import LarpTools.Files (Files, runFilesIO)
import LarpTools.Fixture (Recorded (..), jsonReply, testClient, testToken, testTokenText, withFixture, withFixtureOwnPort)
import LarpTools.Forge.Effect.Downloads (Downloads, runDownloadsHttp)
import LarpTools.Forge.Effect.Releases (Releases, runReleasesHttp)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Release (Asset (..), AssetId (..), AssetName (..), Channel (..), Publication (..), Release (..), ReleaseId (..))
import LarpTools.Forge.Types (Login (..), Tag (..), renderRepoRef)
import LarpTools.Log (LogEvent (..))
import LarpTools.Release.AssetKind (AssetKind (..))
import LarpTools.Release.Checksum (ChecksumError (..), ChecksumSource (..), verifiedPath, verifiedSha256, verifiedSources)
import LarpTools.Release.FetchBase
    ( FetchBaseError (..)
    , FetchInput (..)
    , FetchPlan (..)
    , Fetched (..)
    , checksumPlan
    , describeFetchBaseError
    , fetchBase
    , fetchExitCode
    , planFetch
    , renderFetched
    , sumsFileLimit
    )
import LarpTools.Release.Sha256 (renderSha256, renderSha256Upper, sha256Strict)
import LarpTools.Release.Spec (ReleaseSpec, loadSpec)


tests :: TestTree
tests =
    testGroup
        "Release.FetchBase"
        [ plans
        , scenarios
        , viaServers
        ]


-- | The release this suite fetches, its zips and checksum file.
theTag :: Tag
theTag = Tag "v9.1.0-linux-rc.1"


fullName, updateName :: Text
fullName = "larp-v9.1.0-linux-rc.1-linux-FULL.zip"
updateName = "larp-v9.1.0-linux-rc.1-linux-UPDATE.zip"


fullBytes, updateBytes :: ByteString
fullBytes = "the full zip"
updateBytes = "the update zip"


-- | A checksum file over the given names and bytes (the asset's own
-- format: upper case, two spaces).
sumsOf :: [(Text, ByteString)] -> ByteString
sumsOf entries = TE.encodeUtf8 $ T.unlines [renderSha256Upper (sha256Strict bytes) <> "  " <> name | (name, bytes) <- entries]


-- | Notes with a checksum table, as upstream writes them.
notesOf :: [(Text, ByteString)] -> Text
notesOf entries =
    T.unlines $
        ["## " <> theTag.unTag, "", "### Checksums (SHA-256)", "```"]
            <> [name <> "   " <> renderSha256Upper (sha256Strict bytes) | (name, bytes) <- entries]
            <> ["```"]


-- | An upstream release with the named assets, each served at its URL.
releaseWith :: Text -> [Text] -> Release
releaseWith = releaseOf theTag


-- | 'releaseWith' for another tag.
releaseOf :: Tag -> Text -> [Text] -> Release
releaseOf tag body names =
    Release
        { releaseId = ReleaseId 86
        , tag
        , target = "release/linux-v9.1.0"
        , title = "Game " <> theTag.unTag
        , body
        , author = Login "maintainer"
        , publication = Published
        , channel = PreRelease
        , assets = [Asset {assetId = AssetId i, name = AssetName n, size = 1, download = url n} | (i, n) <- zip [1 ..] names]
        }


url :: Text -> Text
url name = "https://forge.test/upstream/game/releases/download/" <> theTag.unTag <> "/" <> name


-- | A world: the release, the downloads it serves, the folder /into.
worldWith :: Release -> [(Text, ByteString)] -> World
worldWith release served =
    emptyWorld
        { releases = Map.fromList [(upstream, [release])]
        , downloads = Map.fromList [(url n, b) | (n, b) <- served]
        , dirs = Set.fromList ["/into"]
        }


-- | The usual release: both zips, a checksum file and the notes' table,
-- and a Windows zip and another tag's name as decoys.
standard :: (Release, [(Text, ByteString)])
standard =
    ( releaseWith (notesOf zips) (map fst served)
    , served
    )
  where
    zips = [(fullName, fullBytes), (updateName, updateBytes)]
    served = zips <> [("SHA256SUMS.txt", sumsOf zips), ("larp-v9.1.0-linux-rc.1-windows-FULL.zip", "win"), ("larp-v9.0.0-linux-FULL.zip", "old")]


-- | Upstream's v1.4-rc.1 assets as its release lists them: from 1.4 on
-- the channel sits between the version and the pre-release part, while
-- the tag stays @v1.4-rc.1@.
v14Assets :: [Text]
v14Assets =
    [ "larp-v1.4-linux-rc.1-linux-FULL.zip"
    , "larp-v1.4-linux-rc.1-linux-UPDATE.zip"
    , "larp-v1.4-rc.1-windows-FULL.zip"
    , "larp-v1.4-rc.1-windows-UPDATE.zip"
    , "larp-v1.4-amd-rc.1-windows-amd-FULL.zip"
    , "larp-v1.4-arc-rc.1-windows-arc-FULL.zip"
    , "SHA256SUMS.txt"
    ]


input :: ReleaseSpec -> NonEmpty AssetKind -> FetchInput
input spec kinds = FetchInput {repo = upstream, tag = theTag, into = "/into", kinds, spec}


run
    :: World
    -> Eff '[Releases, Downloads, Files, State World, State [FakeCall]] a
    -> (a, World, [FakeCall])
run world = runPureEff . runFake world . runFilesFake . runDownloadsFake . runReleasesFake


both :: NonEmpty AssetKind
both = FullZip :| [UpdateZip]


downloadsOf :: [FakeCall] -> [Text]
downloadsOf calls = [T.takeWhileEnd (/= '/') u | Downloaded u <- calls]


plans :: TestTree
plans =
    testGroup
        "plans"
        [ testCase "one asset per kind by the spec's patterns; decoys of other platforms and tags are not taken" $ do
            spec <- committed
            plan <- assertRight $ planFetch spec both $ fst standard
            [(k, a.name) | (k, a, _) <- NE.toList plan.zips] @?= [(FullZip, AssetName fullName), (UpdateZip, AssetName updateName)]
            (.name) . fst <$> plan.sums @?= Just (AssetName "SHA256SUMS.txt")
        , testCase "v1.3.0's -linux-linux- names and v1.1's -linux-proton- names are found" $ do
            spec <- committed
            let named t = releaseOf (Tag t) ""
            a <- assertRight $ planFetch spec (UpdateZip :| []) $ named "v1.3.0" ["larp-v1.3.0-linux-linux-UPDATE.zip", "larp-v1.3.0-windows-UPDATE.zip"]
            [x.name | (_, x, _) <- NE.toList a.zips] @?= [AssetName "larp-v1.3.0-linux-linux-UPDATE.zip"]
            b <- assertRight $ planFetch spec (FullZip :| []) $ named "v1.1.12" ["larp-v1.1.12-linux-proton-FULL.zip", "larp-v1.1.12-windows-nvidia-FULL.zip"]
            [x.name | (_, x, _) <- NE.toList b.zips] @?= [AssetName "larp-v1.1.12-linux-proton-FULL.zip"]
        , testCase "v1.3.1's -linux-linux- and v1.3.1-linux-rc.3's -linux- names are still found" $ do
            spec <- committed
            let named t = releaseOf (Tag t) ""
            a <- assertRight $ planFetch spec both $ named "v1.3.1" ["larp-v1.3.1-linux-linux-FULL.zip", "larp-v1.3.1-linux-linux-UPDATE.zip", "larp-v1.3.1-windows-FULL.zip"]
            [(k, x.name) | (k, x, _) <- NE.toList a.zips] @?= [(FullZip, AssetName "larp-v1.3.1-linux-linux-FULL.zip"), (UpdateZip, AssetName "larp-v1.3.1-linux-linux-UPDATE.zip")]
            b <- assertRight $ planFetch spec both $ named "v1.3.1-linux-rc.3" ["larp-v1.3.1-linux-rc.3-linux-FULL.zip", "larp-v1.3.1-linux-rc.3-linux-UPDATE.zip", "larp-v1.3.1-amd-rc.3-windows-amd-FULL.zip"]
            [(k, x.name) | (k, x, _) <- NE.toList b.zips] @?= [(FullZip, AssetName "larp-v1.3.1-linux-rc.3-linux-FULL.zip"), (UpdateZip, AssetName "larp-v1.3.1-linux-rc.3-linux-UPDATE.zip")]
        , testCase "v1.4-rc.1: the channel before the pre-release part; FULL and UPDATE found, Windows, AMD and Arc not taken" $ do
            spec <- committed
            let release = releaseOf (Tag "v1.4-rc.1") "" v14Assets
            plan <- assertRight $ planFetch spec both release
            [(k, a.name) | (k, a, _) <- NE.toList plan.zips] @?= [(FullZip, AssetName "larp-v1.4-linux-rc.1-linux-FULL.zip"), (UpdateZip, AssetName "larp-v1.4-linux-rc.1-linux-UPDATE.zip")]
            (.name) . fst <$> plan.sums @?= Just (AssetName "SHA256SUMS.txt")
            only <- assertRight $ planFetch spec (UpdateZip :| []) release
            [(k, a.name) | (k, a, _) <- NE.toList only.zips] @?= [(UpdateZip, AssetName "larp-v1.4-linux-rc.1-linux-UPDATE.zip")]
        , testCase "v1.4-rc.1 with only its Windows, AMD and Arc zips: none is taken, and the looked-for list names the 1.4 form" $ do
            spec <- committed
            let others = filter (not . ("-linux-" `T.isInfixOf`)) v14Assets
            failure <- assertLeft $ planFetch spec (FullZip :| []) $ releaseOf (Tag "v1.4-rc.1") "" others
            failure
                @?= NoSuchAsset
                    FullZip
                    (map AssetName ["larp-v1.4-rc.1-linux-FULL.zip", "larp-v1.4-rc.1-linux-linux-FULL.zip", "larp-v1.4-rc.1-linux-proton-FULL.zip", "larp-v1.4-linux-rc.1-linux-FULL.zip"])
            assertContains "looked for larp-v1.4-rc.1-linux-FULL.zip" $ describeFetchBaseError failure
            assertContains "larp-v1.4-linux-rc.1-linux-FULL.zip)" $ describeFetchBaseError failure
            -- A tag with no pre-release part has no 1.4 form of its own:
            -- the -linux-linux- name already is it, and it is named once.
            final <- assertLeft $ planFetch spec (UpdateZip :| []) $ releaseOf (Tag "v1.4") "" ["larp-v1.4-windows-UPDATE.zip"]
            final @?= NoSuchAsset UpdateZip (map AssetName ["larp-v1.4-linux-UPDATE.zip", "larp-v1.4-linux-linux-UPDATE.zip", "larp-v1.4-linux-proton-UPDATE.zip"])
        , testCase "v1.4-rc.1 with the 1.4 form and an older form of one kind: ambiguous, so exactly one must match" $ do
            spec <- committed
            failure <- assertLeft $ planFetch spec both $ releaseOf (Tag "v1.4-rc.1") "" ("larp-v1.4-rc.1-linux-linux-FULL.zip" : v14Assets)
            failure @?= AssetAmbiguous FullZip [AssetName "larp-v1.4-rc.1-linux-linux-FULL.zip", AssetName "larp-v1.4-linux-rc.1-linux-FULL.zip"]
        , testCase "two-full-assets: two names of one kind are ambiguous; none is missing, naming what was looked for" $ do
            spec <- committed
            two <- assertLeft $ planFetch spec both $ releaseWith "" [fullName, "larp-v9.1.0-linux-rc.1-linux-linux-FULL.zip", updateName]
            two @?= AssetAmbiguous FullZip [AssetName fullName, AssetName "larp-v9.1.0-linux-rc.1-linux-linux-FULL.zip"]
            none <- assertLeft $ planFetch spec both $ releaseWith "" [fullName]
            case none of
                NoSuchAsset UpdateZip names -> AssetName updateName `elem` names @?= True
                other -> fail $ show other
        , testCase "an asset URL a download would refuse is refused at planning" $ do
            spec <- committed
            let r = releaseWith "" [fullName]
                bad = r {assets = [a {download = "http://forge.test/x.zip"} | a <- r.assets]}
            failure <- assertLeft $ planFetch spec (FullZip :| []) bad
            case failure of
                BadAssetUrl n _ -> n @?= AssetName fullName
                other -> fail $ show other
        , testCase "checksumPlan: a zip no source names is refused; the sums file or the notes alone suffice" $ do
            spec <- committed
            plan <- assertRight $ planFetch spec both $ releaseWith "" [fullName, updateName]
            checksumPlan spec plan Nothing @?= Left (NoChecksum $ AssetName fullName)
            withNotes <- assertRight $ planFetch spec both $ releaseWith (notesOf [(fullName, fullBytes), (updateName, updateBytes)]) [fullName, updateName]
            void $ assertRight $ checksumPlan spec withNotes Nothing
        ]


scenarios :: TestTree
scenarios =
    testGroup
        "scenarios"
        [ testCase "install-base-cache-miss: both zips land under their names, verified by the sums file and the notes" $ do
            spec <- committed
            let (release, served) = standard
                (result, after, calls) = run (worldWith release served) $ fetchBase $ input spec both
            fetched <- assertRight result
            [(f.kind, verifiedPath f.file) | f <- NE.toList fetched] @?= [(FullZip, "/into/" <> T.unpack fullName), (UpdateZip, "/into/" <> T.unpack updateName)]
            [verifiedSources f.file | f <- NE.toList fetched] @?= replicate 2 (SumsFile (AssetName "SHA256SUMS.txt") :| [BodyLine])
            Map.keys after.files @?= ["/into/" <> T.unpack fullName, "/into/" <> T.unpack updateName]
            downloadsOf calls @?= ["SHA256SUMS.txt", fullName, updateName]
            mapM_ (assertPlainAscii . renderFetched) fetched
            renderFetched (NE.head fetched) @?= "full /into/" <> fullName <> " " <> renderSha256 (sha256Strict fullBytes) <> " sums-file SHA256SUMS.txt,body-line"
        , testCase "--only update fetches the update zip alone" $ do
            spec <- committed
            let (release, served) = standard
                (result, _, calls) = run (worldWith release served) $ fetchBase $ input spec (UpdateZip :| [])
            fetched <- assertRight result
            (.kind) <$> fetched @?= UpdateZip :| []
            downloadsOf calls @?= ["SHA256SUMS.txt", updateName]
        , testCase "install-base-refusals (digest): the sums file names other bytes: refused, removed, exit 4" $ do
            spec <- committed
            let zips = [(fullName, "other bytes"), (updateName, updateBytes)]
                release = releaseWith "" [fullName, updateName, "SHA256SUMS.txt"]
                served = [(fullName, fullBytes), (updateName, updateBytes), ("SHA256SUMS.txt", sumsOf zips)]
                (result, after, _) = run (worldWith release served) $ fetchBase $ input spec both
            failure <- assertLeft result
            case failure of
                Refused n (Mismatch actual _) -> (n, actual) @?= (AssetName fullName, sha256Strict fullBytes)
                other -> fail $ show other
            fetchExitCode failure @?= 4
            Map.keys after.files @?= []
        , testCase "install-base-refusals (notes): the notes disagree with the sums file: refused, nothing kept" $ do
            spec <- committed
            let zips = [(fullName, fullBytes), (updateName, updateBytes)]
                release = releaseWith (notesOf [(fullName, "not it"), (updateName, updateBytes)]) [fullName, updateName, "SHA256SUMS.txt"]
                served = zips <> [("SHA256SUMS.txt", sumsOf zips)]
                (result, after, _) = run (worldWith release served) $ fetchBase $ input spec both
            failure <- assertLeft result
            case failure of
                Refused n (SourcesDisagree _) -> n @?= AssetName fullName
                other -> fail $ show other
            Map.keys after.files @?= []
        , testCase "install-base-refusals (two): two full zips: refused before any download, exit 3" $ do
            spec <- committed
            let (release, served) = standard
                extra = release {assets = release.assets <> [Asset (AssetId 99) (AssetName "larp-v9.1.0-linux-rc.1-linux-proton-FULL.zip") 1 (url "x")]}
                (result, _, calls) = run (worldWith extra served) $ fetchBase $ input spec both
            failure <- assertLeft result
            fetchExitCode failure @?= 3
            downloadsOf calls @?= []
        , testCase "install-base-refusals (corrupt): the download is not what both sources say: refused, removed" $ do
            spec <- committed
            let (release, served) = standard
                corrupt = [(n, if n == fullName then BS.take 4 b else b) | (n, b) <- served]
                (result, after, _) = run (worldWith release corrupt) $ fetchBase $ input spec both
            failure <- assertLeft result
            case failure of
                Refused n (Mismatch _ (_ :| [_])) -> n @?= AssetName fullName
                other -> fail $ show other
            Map.keys after.files @?= []
        , testCase "no checksum anywhere: refused before any zip is downloaded" $ do
            spec <- committed
            let release = releaseWith "## notes without checksums" [fullName, updateName]
                (result, _, calls) = run (worldWith release [(fullName, fullBytes), (updateName, updateBytes)]) $ fetchBase $ input spec both
            result @?= Left (NoChecksum $ AssetName fullName)
            downloadsOf calls @?= []
        , testCase "the notes alone are a source when the release has no checksum file (control)" $ do
            spec <- committed
            let zips = [(fullName, fullBytes), (updateName, updateBytes)]
                release = releaseWith (notesOf zips) [fullName, updateName]
                (result, _, _) = run (worldWith release zips) $ fetchBase $ input spec both
            fetched <- assertRight result
            verifiedSources . (.file) <$> fetched @?= (BodyLine :| []) :| [BodyLine :| []]
        , testCase "a damaged checksum file stops the run before any zip is downloaded" $ do
            spec <- committed
            let (release, served) = standard
                damaged = [(n, if n == "SHA256SUMS.txt" then "not a checksum\n" else b) | (n, b) <- served]
                (result, _, calls) = run (worldWith release damaged) $ fetchBase $ input spec both
            failure <- assertLeft result
            case failure of
                SumsUnreadable n _ -> n @?= AssetName "SHA256SUMS.txt"
                other -> fail $ show other
            downloadsOf calls @?= ["SHA256SUMS.txt"]
        , testCase "a file already at a zip's path: refused before any zip download, the file kept" $ do
            spec <- committed
            let (release, served) = standard
                world = (worldWith release served) {files = Map.fromList [("/into/" <> T.unpack updateName, "mine")]}
                (result, after, calls) = run world $ fetchBase $ input spec both
            result @?= Left (TargetExists $ "/into/" <> T.unpack updateName)
            Map.lookup ("/into/" <> T.unpack updateName) after.files @?= Just "mine"
            downloadsOf calls @?= ["SHA256SUMS.txt"]
        , testCase "a missing folder is refused" $ do
            spec <- committed
            let (release, served) = standard
                (result, _, _) = run (worldWith release served) {dirs = Set.empty} $ fetchBase $ input spec both
            result @?= Left (IntoMissing "/into")
        , testCase "the second zip failing leaves the first verified and no part file" $ do
            spec <- committed
            let (release, served) = standard
                world = (worldWith release served) {downloads = Map.delete (url updateName) (Map.fromList [(url n, b) | (n, b) <- served])}
                (result, after, _) = run world $ fetchBase $ input spec both
            failure <- assertLeft result
            fetchExitCode failure @?= 1
            Map.keys after.files @?= ["/into/" <> T.unpack fullName]
        , testCase "no such release: exit 3; a challenged host: unreadable, exit 1" $ do
            spec <- committed
            let (missing, _, _) = run emptyWorld {dirs = Set.fromList ["/into"]} $ fetchBase $ input spec both
                (blocked, _, _) = run (uncurry worldWith standard) {blockedBy = Just $ Forbidden (error "unused") "x"} $ fetchBase $ input spec both
            either fetchExitCode (const 0) missing @?= 3
            case blocked of
                Left (ReleaseUnreadable _) -> pure ()
                other -> fail $ show other
            assertContains (renderRepoRef upstream) $ either describeFetchBaseError (const "") missing
        ]


-- | The real interpreters: the forge on one server, its downloads
-- redirected to a storage server with a signature in the query.
viaServers :: TestTree
viaServers =
    testGroup
        "via a forge and a storage host"
        [ testCase "the token on API requests only, never on a download or its redirect; no signature in the log" $ do
            let zips = [(fullName, fullBytes), (updateName, updateBytes)]
            withSystemTempDirectory "fetch-base" $ \dir -> do
                (result, events, forgeRequests, storageRequests) <- serverFetch dir $ Map.fromList $ zips <> [("SHA256SUMS.txt", sumsOf zips)]
                fetched <- assertRight result
                [verifiedSha256 f.file | f <- NE.toList fetched] @?= map (sha256Strict . snd) zips
                names <- listDirectory dir
                sort names @?= sort [T.unpack fullName, T.unpack updateName]
                BS.readFile (dir </> T.unpack fullName) >>= (@?= fullBytes)
                let hasToken r = any (\(k, v) -> k == "Authorization" && TE.encodeUtf8 testTokenText `BS.isInfixOf` v) r.headers
                    isApi r = take 2 r.path == ["api", "v1"]
                [hasToken r | r <- forgeRequests, isApi r] @?= [True]
                [hasToken r | r <- forgeRequests, not (isApi r)] @?= [False, False, False]
                map hasToken storageRequests @?= [False, False, False]
                all (any ((== "User-Agent") . fst) . (.headers)) (forgeRequests <> storageRequests) @?= True
                [() | DownloadSent _ <- events] @?= replicate 6 ()
                [u | DownloadSent u <- events, "sig" `T.isInfixOf` u] @?= []
        , testCase "a checksum file over the limit is unreadable, and no zip is downloaded" $ do
            let zips = [(fullName, fullBytes), (updateName, updateBytes)]
                padded = sumsOf zips <> BS.replicate (fromIntegral sumsFileLimit) 10
            withSystemTempDirectory "fetch-base" $ \dir -> do
                (result, _, _, storageRequests) <- serverFetch dir $ Map.fromList $ zips <> [("SHA256SUMS.txt", padded)]
                case result of
                    Left (SumsUnreadable n _) -> n @?= AssetName "SHA256SUMS.txt"
                    other -> fail $ show other
                map (.path) storageRequests @?= [["store", "SHA256SUMS.txt"]]
        ]


-- | Fetch both zips into a folder through the real interpreters: the
-- result, the log, and what each server saw.
serverFetch
    :: FilePath
    -> Map.Map Text ByteString
    -> IO (Either FetchBaseError (NonEmpty Fetched), [LogEvent], [Recorded], [Recorded])
serverFetch dir stored = do
    spec <- committed
    let storage r = pure $ case r.path of
            ["store", name] | Just b <- Map.lookup name stored -> responseLBS status200 [] $ LBS.fromStrict b
            _ -> responseLBS status404 [] "missing"
    withFixture storage $ \storagePort storageSeen -> do
        let forge forgePort r = pure $ case r.path of
                ["api", "v1", "repos", "upstream", "game", "releases", "tags", t]
                    | t == theTag.unTag -> jsonReply status200 [] $ Aeson.encode $ releaseJson forgePort (Map.keys stored) (notesOf [])
                ["dl", name] ->
                    responseLBS
                        status302
                        [("Location", BC.pack $ "http://localhost:" <> show storagePort <> "/store/" <> T.unpack name <> "?sig=s3cr3t")]
                        ""
                _ -> jsonReply status404 [] "{\"message\":\"not found\"}"
        withFixtureOwnPort forge $ \forgePort forgeSeen -> do
            client <- testClient forgePort (Just testToken)
            (result, events) <-
                runEff
                    . runLogCollect
                    . runFilesIO
                    . runDownloadsHttp client
                    . runReleasesHttp client
                    $ fetchBase (input spec both) {into = dir}
            (result,events,,) <$> forgeSeen <*> storageSeen
  where
    releaseJson port names body =
        Aeson.object
            [ "id" Aeson..= (86 :: Int)
            , "tag_name" Aeson..= theTag.unTag
            , "target_commitish" Aeson..= ("release/linux-v9.1.0" :: Text)
            , "name" Aeson..= ("Game" :: Text)
            , "body" Aeson..= body
            , "author" Aeson..= Aeson.object ["login" Aeson..= ("maintainer" :: Text)]
            , "draft" Aeson..= False
            , "prerelease" Aeson..= True
            , "assets"
                Aeson..= [ Aeson.object
                            [ "id" Aeson..= i
                            , "name" Aeson..= n
                            , "size" Aeson..= (1 :: Int)
                            , "browser_download_url" Aeson..= ("http://127.0.0.1:" <> T.pack (show port) <> "/dl/" <> n)
                            ]
                         | (i, n) <- zip [1 :: Int ..] names
                         ]
            ]


committed :: IO ReleaseSpec
committed = loadSpec "spec/releases.toml" >>= assertRight
