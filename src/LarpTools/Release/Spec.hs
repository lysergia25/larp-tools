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
    , zipPatterns
    , candidateNames
    , NamePattern
    , mkNamePattern
    , renderNamePattern
    , patternName
    , splitTag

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
import Data.Char (isDigit)
import Data.Foldable (toList)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty)
import Data.Maybe (mapMaybe)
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
import LarpTools.IOProblem (describeIOProblem, ioProblem)
import LarpTools.Release.AssetKind (AssetKind (..))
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


-- | A kind's name patterns.
zipPatterns :: ReleaseSpec -> AssetKind -> NonEmpty NamePattern
zipPatterns spec = \case
    FullZip -> spec.linuxFull
    UpdateZip -> spec.linuxUpdate


-- | The names a kind's patterns give for a tag, in the spec's order and
-- each once (two patterns may give one name, as the split form does for
-- a tag with no pre-release part). A release must hold exactly one.
candidateNames :: ReleaseSpec -> AssetKind -> Tag -> [AssetName]
candidateNames spec kind tag = nub $ mapMaybe (`patternName` tag) $ toList $ zipPatterns spec kind


-- | An asset name made from the release's tag: the whole tag once, as
-- @{tag}@; or the tag split into its version and the rest, as
-- @{version}@ then @{pre}@, each once (from 1.4 on upstream puts the
-- channel between them: @larp-v1.4-linux-rc.1-linux-FULL.zip@ for the
-- tag @v1.4-rc.1@).
data NamePattern
    = WholeTag Text Text
    | SplitTag Text Text Text
    deriving stock (Eq, Show)


-- | Accept text with exactly one @{tag}@, or exactly one @{version}@
-- followed by exactly one @{pre}@, and no other brace.
mkNamePattern :: Text -> Either Text NamePattern
mkNamePattern raw = case T.splitOn "{tag}" raw of
    [before, after] -> WholeTag before after <$ plain [before, after]
    [_] -> case T.splitOn "{version}" raw of
        [before, rest] | [middle, after] <- T.splitOn "{pre}" rest -> SplitTag before middle after <$ plain [before, middle, after]
        _ -> Left once
    _ -> Left once
  where
    plain parts
        | T.any (`elem` ['{', '}']) (T.concat parts) = Left $ "a stray brace in the pattern " <> raw
        | otherwise = Right ()
    once = "the pattern " <> raw <> " must hold {tag} once, or {version} then {pre} once each"


-- | The pattern as written.
renderNamePattern :: NamePattern -> Text
renderNamePattern = \case
    WholeTag before after -> before <> "{tag}" <> after
    SplitTag before middle after -> before <> "{version}" <> middle <> "{pre}" <> after


-- | The asset name the pattern gives for a tag; a split pattern gives
-- none for a tag that does not start with a version.
patternName :: NamePattern -> Tag -> Maybe AssetName
patternName namePattern tag =
    AssetName <$> case namePattern of
        WholeTag before after -> Just $ before <> tag.unTag <> after
        SplitTag before middle after -> (\(version, pre) -> before <> version <> middle <> pre <> after) <$> splitTag tag


-- | A tag's version (@v@ and dot-separated numbers, such as @v1.4@) and
-- the rest after it, its pre-release part (@-rc.1@, or empty); nothing
-- for a tag that does not start with a version.
splitTag :: Tag -> Maybe (Text, Text)
splitTag tag = do
    rest <- T.stripPrefix "v" tag.unTag
    let (number, pre) = T.span (\c -> isDigit c || c == '.') rest
    if all (\part -> not (T.null part) && T.all isDigit part) (T.splitOn "." number)
        then Just ("v" <> number, pre)
        else Nothing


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
        Left (e :: IOException) -> pure $ Left $ T.pack path <> ": " <> describeIOProblem (ioProblem e)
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
