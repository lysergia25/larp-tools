{- | @larp-tools fetch-base@: download upstream's official Linux zips of a
release and keep only what its checksums vouch for. The release is read
from the host's upstream repository; the zips are picked by the spec's
name patterns (exactly one per kind); each zip's checksum sources (the
release's checksum file, the notes' lines) must name it, agree, and match
the downloaded bytes. A zip is downloaded under a hidden part name and
moved to its own name only once verified, so a file under the asset's
name in the folder is always a verified one.

The decisions are pure ('planFetch', 'checksumPlan'); 'fetchBase'
gathers, then downloads and verifies through effects.
-}
module LarpTools.Release.FetchBase
    ( -- * Running
      FetchInput (..)
    , Fetched (..)
    , fetchBase
    , renderFetched
    , sumsFileLimit

      -- * Decisions
    , FetchPlan (..)
    , planFetch
    , checksumPlan
    , partName

      -- * Errors
    , FetchBaseError (..)
    , describeFetchBaseError
    , fetchExitCode
    ) where

import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Foldable (toList)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Numeric.Natural (Natural)
import System.FilePath ((</>))

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Files (FileFailure, Files, describeFileFailure, pathExists, removeFile)
import LarpTools.Forge.Effect.Downloads (Downloads, downloadToFile, fetchBytes)
import LarpTools.Forge.Effect.Releases (Releases, getReleaseByTag)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Http (DownloadFailure, DownloadUrl, describeDownloadFailure, mkDownloadUrl)
import LarpTools.Forge.Release (Asset (..), AssetName (..), Release (..))
import LarpTools.Forge.Types (RepoRef, Tag (..), renderRepoRef)
import LarpTools.Release.AssetKind (AssetKind (..), renderAssetKind)
import LarpTools.Release.Checksum
    ( ChecksumError (..)
    , ChecksumSource
    , Verified
    , describeChecksumError
    , parseBodyLines
    , parseSumsFile
    , promote
    , renderChecksumSource
    , sourcesFor
    , verifiedPath
    , verifiedSha256
    , verifiedSources
    , verifyFile
    )
import LarpTools.Release.Sha256 (Sha256, renderSha256)
import LarpTools.Release.Spec (ReleaseSpec (..), patternName, zipPatterns)


-- | What to fetch, and where to.
data FetchInput = FetchInput
    { repo :: RepoRef
    -- ^ Upstream, on the selected host.
    , tag :: Tag
    , into :: FilePath
    -- ^ An existing folder; each zip lands here under its asset name.
    , kinds :: NonEmpty AssetKind
    , spec :: ReleaseSpec
    }
    deriving stock (Eq, Show)


-- | One zip fetched and verified.
data Fetched = Fetched
    { kind :: AssetKind
    , asset :: AssetName
    , file :: Verified FilePath
    }
    deriving stock (Eq, Show)


-- | What the release offers for the kinds asked: one asset per kind, and
-- the checksum file to read, if it carries one.
data FetchPlan = FetchPlan
    { zips :: NonEmpty (AssetKind, Asset, DownloadUrl)
    , sums :: Maybe (Asset, DownloadUrl)
    , body :: Text
    }
    deriving stock (Eq, Show)


-- | The largest checksum file read: 64 KiB.
sumsFileLimit :: Natural
sumsFileLimit = 65_536


-- | Pick the assets: for each kind, the one asset whose name a pattern
-- gives for the tag; and the first of the spec's checksum files the
-- release has. Every URL must be one 'LarpTools.Forge.Http.download'
-- accepts.
planFetch :: ReleaseSpec -> NonEmpty AssetKind -> Release -> Either FetchBaseError FetchPlan
planFetch spec kinds release = do
    zips <- forM (NE.nub kinds) $ \kind -> do
        let names = map (`patternName` release.tag) $ toList $ zipPatterns spec kind
        case filter ((`elem` names) . (.name)) release.assets of
            [one] -> (kind,one,) <$> urlOf one
            [] -> Left $ NoSuchAsset kind names
            several -> Left $ AssetAmbiguous kind $ map (.name) several
    sums <- traverse (\a -> (a,) <$> urlOf a) $ listToMaybe [a | name <- toList spec.sumsFiles, Just a <- [find ((== name) . (.name)) release.assets]]
    pure FetchPlan {zips, sums, body = release.body}
  where
    urlOf a = either (Left . BadAssetUrl a.name) Right $ mkDownloadUrl a.download


-- | Each zip with its checksums, from the checksum file's entries (when
-- the release has one) and the notes; a zip no source names is refused.
checksumPlan
    :: ReleaseSpec
    -> FetchPlan
    -> Maybe [(AssetName, Sha256)]
    -- ^ The checksum file's entries.
    -> Either FetchBaseError (NonEmpty (AssetKind, Asset, DownloadUrl, NonEmpty (ChecksumSource, Sha256)))
checksumPlan spec plan entries =
    forM plan.zips $ \(kind, asset, url) ->
        maybe (Left $ NoChecksum asset.name) (Right . (kind,asset,url,)) $
            NE.nonEmpty $
                sourcesFor spec.checksumSources sumsEntries (parseBodyLines plan.body) asset.name
  where
    sumsEntries = (,) <$> fmap ((.name) . fst) plan.sums <*> entries


-- | The hidden name a zip downloads under until it is verified.
partName :: AssetName -> FilePath
partName name = "." <> T.unpack name.unAssetName <> ".part"


-- | Fetch the release's zips into the folder: read the release, plan,
-- read the checksum file, check nothing is in the way, then download and
-- verify each zip in turn. A zip that fails leaves nothing behind; zips
-- verified before it stay.
fetchBase
    :: (Releases :> es, Downloads :> es, Files :> es)
    => FetchInput
    -> Eff es (Either FetchBaseError (NonEmpty Fetched))
fetchBase input = runExceptT $ do
    release <-
        ExceptT $
            getReleaseByTag input.repo input.tag <&&> \case
                NotFound _ -> NoSuchRelease input.repo input.tag
                other -> ReleaseUnreadable other
    plan <- except $ planFetch input.spec input.kinds release
    entries <- forM plan.sums $ \(asset, url) -> do
        raw <- ExceptT $ either (Left . SumsUnreadable asset.name . describeDownloadFailure) Right <$> fetchBytes url sumsFileLimit
        text <- except $ either (const $ Left $ SumsUnreadable asset.name "not UTF-8") Right $ TE.decodeUtf8' raw
        except $ either (Left . SumsUnreadable asset.name) Right $ parseSumsFile text
    checked <- except $ checksumPlan input.spec plan entries
    exists <- lift $ pathExists input.into
    unless exists $ throwE $ IntoMissing input.into
    forM_ checked $ \(_, asset, _, _) -> do
        let target = input.into </> T.unpack asset.name.unAssetName
        taken <- lift $ pathExists target
        when taken $ throwE $ TargetExists target
    forM checked $ \(kind, asset, url, sources) -> do
        let part = input.into </> partName asset.name
            target = input.into </> T.unpack asset.name.unAssetName
        orDrop part (DownloadFailed asset.name) $ downloadToFile url part
        verified <- orDrop part (Refused asset.name) $ verifyFile sources part
        moved <- orDrop part FileFailed $ promote verified target
        pure Fetched {kind, asset = asset.name, file = moved}
  where
    (<&&>) action f = either (Left . f) Right <$> action


-- | A step on a zip's part file: on failure, remove the part, then fail.
orDrop :: (Files :> es) => FilePath -> (e -> FetchBaseError) -> Eff es (Either e a) -> ExceptT FetchBaseError (Eff es) a
orDrop part wrap action = lift action >>= either (\e -> lift (removeFile part) >> throwE (wrap e)) pure


-- | One line per zip: kind, path, SHA-256 and the sources it matched, as
-- @update /dir/x.zip 1afe... sums-file SHA256SUMS.txt,body-line@.
renderFetched :: Fetched -> Text
renderFetched f =
    T.unwords
        [ renderAssetKind f.kind
        , T.pack $ verifiedPath f.file
        , renderSha256 $ verifiedSha256 f.file
        , T.intercalate "," $ map renderChecksumSource $ toList $ verifiedSources f.file
        ]


-- | Why nothing (or not everything) was fetched.
data FetchBaseError
    = NoSuchRelease RepoRef Tag
    | ReleaseUnreadable ApiFailure
    | -- | No asset has a name the kind's patterns give: the names tried.
      NoSuchAsset AssetKind [AssetName]
    | AssetAmbiguous AssetKind [AssetName]
    | BadAssetUrl AssetName Text
    | -- | The checksum file could not be downloaded or read.
      SumsUnreadable AssetName Text
    | -- | No source gives the zip a checksum.
      NoChecksum AssetName
    | IntoMissing FilePath
    | -- | Something is already at a zip's path; nothing is replaced.
      TargetExists FilePath
    | DownloadFailed AssetName DownloadFailure
    | -- | The checksums refuse the zip; it was removed.
      Refused AssetName ChecksumError
    | FileFailed FileFailure
    deriving stock (Eq, Show)


-- | One line for a person.
describeFetchBaseError :: FetchBaseError -> Text
describeFetchBaseError = \case
    NoSuchRelease repo tag -> renderRepoRef repo <> " has no release " <> tag.unTag
    ReleaseUnreadable failure -> "cannot read the release: " <> describeApiFailure failure
    NoSuchAsset kind names -> "the release has no " <> renderAssetKind kind <> " zip (looked for " <> commas (map (.unAssetName) names) <> ")"
    AssetAmbiguous kind names -> "the release has several " <> renderAssetKind kind <> " zips: " <> commas (map (.unAssetName) names)
    BadAssetUrl name why -> name.unAssetName <> ": " <> why
    SumsUnreadable name why -> "cannot read the checksum file " <> name.unAssetName <> ": " <> why
    NoChecksum name -> name.unAssetName <> " has no checksum in the checksum file or the notes; refusing it"
    IntoMissing path -> "no folder " <> T.pack path
    TargetExists path -> T.pack path <> " already exists; nothing is replaced"
    DownloadFailed name failure -> "cannot download " <> name.unAssetName <> ": " <> describeDownloadFailure failure
    Refused name failure -> name.unAssetName <> " is refused, and removed: " <> describeChecksumError failure
    FileFailed failure -> describeFileFailure failure
  where
    commas = T.intercalate ", "


-- | The exit code: 1 the forge, a download or the disk failed; 2 the
-- folder is missing or a zip is already there; 3 the release lacks what
-- the spec needs (the release, one zip of a kind, a checksum); 4 the
-- checksums refused a zip.
fetchExitCode :: FetchBaseError -> Int
fetchExitCode = \case
    ReleaseUnreadable _ -> 1
    SumsUnreadable _ _ -> 1
    DownloadFailed _ _ -> 1
    FileFailed _ -> 1
    IntoMissing _ -> 2
    TargetExists _ -> 2
    NoSuchRelease _ _ -> 3
    NoSuchAsset _ _ -> 3
    AssetAmbiguous _ _ -> 3
    BadAssetUrl _ _ -> 3
    NoChecksum _ -> 3
    Refused _ _ -> 4
