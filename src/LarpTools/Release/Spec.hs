{- | What the tool knows about upstream's releases, read from
@spec/releases.toml@ into closed types: the Linux zips' names, the
checksum files and where checksums come from, the fields of upstream's
@BUILD.txt@, the cache-label rules, and where a snapshot keeps its
release inputs. Unknown keys and values are refused, as in the config.
-}
module LarpTools.Release.Spec
    ( -- * The spec
      ReleaseSpec (..)
    , loadSpec
    , parseSpec
    , defaultSpecPath

      -- * Assets
    , AssetKind (..)
    , renderAssetKind
    , zipPatterns
    , NamePattern
    , mkNamePattern
    , renderNamePattern
    , patternName

      -- * Checksums
    , ChecksumKind (..)
    , renderChecksumKind

      -- * BUILD.txt
    , BuildTxtSpec (..)

      -- * Cache labels
    , CacheLabel (..)
    , renderCacheLabel
    , CacheRule (..)
    , cacheLabel
    ) where

import Control.Exception (IOException, try)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Numeric.Natural (Natural)
import Toml (Result (..), decode)
import Toml.Schema
    ( FromValue (..)
    , Matcher
    , ParseTable
    , Value'
    , listOf
    , parseTableFromValue
    , reqKey
    , reqKeyOf
    )

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Forge.Release (AssetName (..))
import LarpTools.Forge.Types (Tag (..))
import Paths_larp_tools (getDataFileName)


-- | The whole spec.
data ReleaseSpec = ReleaseSpec
    { linuxFull :: NonEmpty NamePattern
    , linuxUpdate :: NonEmpty NamePattern
    , sumsFiles :: NonEmpty AssetName
    -- ^ Checksum files a release may carry, in @sha256sum@'s format.
    , checksumSources :: NonEmpty ChecksumKind
    -- ^ Where checksums come from, in the order they are read.
    , buildTxt :: BuildTxtSpec
    , cacheRules :: [CacheRule]
    , inputsDir :: Text
    -- ^ Where a snapshot's inputs commit keeps the release's inputs,
    -- relative to the repository's top.
    , shaderInputs :: NonEmpty Text
    -- ^ What the compiled shaders are made from: when none of these
    -- paths differs from the base release, our zip keeps the official
    -- compiled shaders.
    , packaging :: NonEmpty Text
    -- ^ The files under @Larp/@ our UPDATE zip takes from the base
    -- release's own UPDATE zip (they are not in the source tree).
    }
    deriving stock (Eq, Show)


-- | The two kinds of zip a Linux release ships.
data AssetKind
    = -- | The whole package, for a new install.
      FullZip
    | -- | What changed, extracted over an install.
      UpdateZip
    deriving stock (Eq, Ord, Show, Bounded, Enum)


-- | @full@ or @update@, as the command line and output spell them.
renderAssetKind :: AssetKind -> Text
renderAssetKind = \case
    FullZip -> "full"
    UpdateZip -> "update"


-- | A kind's name patterns.
zipPatterns :: ReleaseSpec -> AssetKind -> NonEmpty NamePattern
zipPatterns spec = \case
    FullZip -> spec.linuxFull
    UpdateZip -> spec.linuxUpdate


-- | An asset name with the release's tag in it once, as @{tag}@.
data NamePattern = NamePattern Text Text
    deriving stock (Eq, Show)


-- | Accept text with exactly one @{tag}@ and no other brace.
mkNamePattern :: Text -> Either Text NamePattern
mkNamePattern raw = case T.splitOn "{tag}" raw of
    [before, after]
        | T.any (`elem` ['{', '}']) (before <> after) -> Left $ "a stray brace in the pattern " <> raw
        | otherwise -> Right $ NamePattern before after
    _ -> Left $ "the pattern " <> raw <> " must hold {tag} once"


-- | The pattern as written.
renderNamePattern :: NamePattern -> Text
renderNamePattern (NamePattern before after) = before <> "{tag}" <> after


-- | The asset name the pattern gives for a tag.
patternName :: NamePattern -> Tag -> AssetName
patternName (NamePattern before after) tag = AssetName $ before <> tag.unTag <> after


-- | Where an asset's checksum may come from.
data ChecksumKind
    = -- | A checksum file attached to the release.
      SumsFileKind
    | -- | A @NAME  HEX@ line in the release's notes.
      BodyLineKind
    deriving stock (Eq, Ord, Show, Bounded, Enum)


-- | @sums-file@ or @body-line@, as the spec and output spell them.
renderChecksumKind :: ChecksumKind -> Text
renderChecksumKind = \case
    SumsFileKind -> "sums-file"
    BodyLineKind -> "body-line"


-- | Upstream's @Larp/BUILD.txt@: free header lines, then named fields in
-- order (see "LarpTools.Release.BuildTxt").
data BuildTxtSpec = BuildTxtSpec
    { headerLines :: Natural
    , fields :: NonEmpty Text
    }
    deriving stock (Eq, Show)


-- | What updating does to a player's shader and pipeline caches, as far
-- as changed paths can tell; ordered from least to most.
data CacheLabel
    = ProbablyNone
    | PartialOrFull
    | Full
    deriving stock (Eq, Ord, Show, Bounded, Enum)


-- | As the release notes word it.
renderCacheLabel :: CacheLabel -> Text
renderCacheLabel = \case
    ProbablyNone -> "probably none"
    PartialOrFull -> "PARTIAL or FULL possible"
    Full -> "FULL"


-- | A path and the label a change at or under it gives.
data CacheRule = CacheRule
    { path :: Text
    , label :: CacheLabel
    }
    deriving stock (Eq, Show)


-- | The label of a change, from the paths it touches: the highest label
-- among the rules a path is at or under; 'ProbablyNone' when none is.
cacheLabel :: [CacheRule] -> [Text] -> CacheLabel
cacheLabel rules changed =
    maximum $ ProbablyNone : [rule.label | rule <- rules, file <- changed, under rule.path file]
  where
    under dir file =
        let dir' = T.dropWhileEnd (== '/') dir
         in file == dir' || (dir' <> "/") `T.isPrefixOf` file


-- | @spec/releases.toml@ as installed with the tool.
defaultSpecPath :: IO FilePath
defaultSpecPath = getDataFileName "spec/releases.toml"


-- | Read and decode a spec file; the error names the file.
loadSpec :: FilePath -> IO (Either Text ReleaseSpec)
loadSpec path =
    try (T.readFile path) >>= \case
        Left (e :: IOException) -> pure $ Left $ T.pack path <> ": " <> T.pack (show e)
        Right text -> pure $ either (Left . (\problems -> T.pack path <> ": " <> T.intercalate "; " problems)) Right $ parseSpec text


-- | Decode a spec's text; every problem found.
parseSpec :: Text -> Either [Text] ReleaseSpec
parseSpec text = case decode text of
    Failure errs -> Left $ map T.pack errs
    Success [] (SpecFile spec) -> Right spec
    Success warnings _ -> Left $ map T.pack warnings


-- | The file's decoder; the domain types stay free of TOML instances.
newtype SpecFile = SpecFile ReleaseSpec


instance FromValue SpecFile where
    fromValue = parseTableFromValue $ do
        (linuxFull, linuxUpdate, sumsFiles) <- reqKeyOf "assets" $ parseTableFromValue assetsTable
        checksumSources <- reqKeyOf "checksums" $ parseTableFromValue $ reqKeyOf "sources" $ nonEmptyOf "sources" checksumKind
        buildTxt <- reqKeyOf "build-txt" $ parseTableFromValue buildTxtTable
        cacheRules <- reqKeyOf "cache-label" $ listOf $ \_ -> parseTableFromValue cacheRuleTable
        (inputsDir, shaderInputs, packaging) <- reqKeyOf "fork-release" $ parseTableFromValue $ do
            dir <- reqKey "inputs-dir"
            shaders <- reqKeyOf "shader-inputs" $ nonEmptyOf "shader-inputs" fromValue
            files <- reqKeyOf "packaging" $ nonEmptyOf "packaging" fromValue
            pure (dir, shaders, files)
        pure $ SpecFile ReleaseSpec {linuxFull, linuxUpdate, sumsFiles, checksumSources, buildTxt, cacheRules, inputsDir, shaderInputs, packaging}


assetsTable :: ParseTable l (NonEmpty NamePattern, NonEmpty NamePattern, NonEmpty AssetName)
assetsTable = do
    full <- reqKeyOf "linux-full" $ nonEmptyOf "linux-full" $ validated mkNamePattern
    update <- reqKeyOf "linux-update" $ nonEmptyOf "linux-update" $ validated mkNamePattern
    sums <- reqKeyOf "sums-files" $ nonEmptyOf "sums-files" $ fmap AssetName . fromValue
    pure (full, update, sums)


buildTxtTable :: ParseTable l BuildTxtSpec
buildTxtTable = do
    headerLines <- reqKey "header-lines"
    fields <- reqKeyOf "fields" $ nonEmptyOf "fields" fromValue
    pure BuildTxtSpec {headerLines, fields}


cacheRuleTable :: ParseTable l CacheRule
cacheRuleTable = do
    path <- reqKey "path"
    label <-
        reqKeyOf "label" $
            fromValue >=> \case
                "full" -> pure Full
                "partial-or-full" -> pure PartialOrFull
                other -> fail $ "label: full or partial-or-full, not " <> show (other :: Text)
    pure CacheRule {path, label}
  where
    (>=>) f g v = f v >>= g


checksumKind :: Value' l -> Matcher l ChecksumKind
checksumKind v =
    fromValue v >>= \case
        "sums-file" -> pure SumsFileKind
        "body-line" -> pure BodyLineKind
        other -> fail $ "sources: sums-file or body-line, not " <> show (other :: Text)


-- | A non-empty array, each element decoded.
nonEmptyOf :: String -> (Value' l -> Matcher l a) -> Value' l -> Matcher l (NonEmpty a)
nonEmptyOf key element v = do
    items <- listOf (const element) v
    maybe (fail $ key <> ": give at least one") pure $ NE.nonEmpty items


-- | A text value through a validating constructor.
validated :: (Text -> Either Text a) -> Value' l -> Matcher l a
validated mk v = do
    raw <- fromValue v
    either (fail . T.unpack) pure $ mk raw
