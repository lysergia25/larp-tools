{- | Checksums of downloaded files and the one way to trust a file:
'Verified'. Checksums come from a release's checksum file and from
@NAME  HEX@ lines in its notes; 'verifyFile' takes a non-empty list of
them, so no file is accepted without one, and refuses a file when the
sources disagree among themselves or with the file. 'Verified' has no
exported constructor: only 'verifyFile' (and 'promote', which moves a
verified file) makes one, so code that takes a 'Verified' path can only
be handed a checked file.
-}
module LarpTools.Release.Checksum
    ( -- * Sources
      ChecksumSource (..)
    , sourceKind
    , renderChecksumSource
    , parseSumsFile
    , parseBodyLines
    , sourcesFor

      -- * Judging
    , ChecksumError (..)
    , describeChecksumError
    , judge

      -- * Verified files
    , Verified
    , verifiedPath
    , verifiedSha256
    , verifiedSources
    , verifyFile
    , promote
    ) where

import Data.Foldable (toList)
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Effectful (Eff, (:>))

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import LarpTools.Files (FileFailure (..), Files, describeFileFailure, hashFile, moveFile, pathExists)
import LarpTools.Forge.Release (AssetName (..))
import LarpTools.IOProblem (IOProblem (..))
import LarpTools.Release.Sha256 (Sha256, parseSha256, renderSha256)
import LarpTools.Release.Spec (ChecksumKind (..), renderChecksumKind)


-- | Where one checksum came from.
data ChecksumSource
    = -- | The release's checksum file of this name.
      SumsFile AssetName
    | -- | A line in the release's notes.
      BodyLine
    deriving stock (Eq, Show)


-- | The spec's kind of a source.
sourceKind :: ChecksumSource -> ChecksumKind
sourceKind = \case
    SumsFile _ -> SumsFileKind
    BodyLine -> BodyLineKind


-- | @sums-file SHA256SUMS.txt@ or @body-line@.
renderChecksumSource :: ChecksumSource -> Text
renderChecksumSource = \case
    SumsFile name -> renderChecksumKind SumsFileKind <> " " <> name.unAssetName
    BodyLine -> renderChecksumKind BodyLineKind


-- | A checksum file in @sha256sum@'s format: every non-blank line is 64
-- hex digits, a space, then a space or @*@ (binary mode), then the name.
-- A line of any other shape makes the whole file unreadable, so a
-- damaged entry is never skipped in silence.
parseSumsFile :: Text -> Either Text [(AssetName, Sha256)]
parseSumsFile text = traverse entry [line | line <- map (T.dropWhileEnd (`elem` ['\r', ' '])) (T.lines text), not (T.null line)]
  where
    entry line = case T.splitAt 64 line of
        (hex, rest)
            | Just (' ', rest') <- T.uncons rest
            , Just (mode, name) <- T.uncons rest'
            , mode `elem` [' ', '*']
            , not (T.null name) ->
                (AssetName name,) <$> parseSha256 hex
        _ -> Left $ "not a checksum line (HEX  NAME): " <> line


-- | The notes' checksum lines: a line of exactly two words, a name and 64
-- hex digits (upstream writes them in a table, upper case). Other lines
-- are prose and are skipped.
parseBodyLines :: Text -> [(AssetName, Sha256)]
parseBodyLines body =
    [ (AssetName name, sha)
    | line <- T.lines body
    , [name, hex] <- [T.words line]
    , Right sha <- [parseSha256 hex]
    ]


-- | The checksums the sources give an asset, in the order of the spec's
-- kinds: the checksum file's entries (if the release has one), then the
-- notes' lines. Every entry for the name counts, so a source that names
-- the asset twice with two values disagrees with itself.
sourcesFor
    :: NonEmpty ChecksumKind
    -> Maybe (AssetName, [(AssetName, Sha256)])
    -- ^ The checksum file's name and its entries.
    -> [(AssetName, Sha256)]
    -- ^ The notes' lines.
    -> AssetName
    -> [(ChecksumSource, Sha256)]
sourcesFor order sums body asset = concatMap fromKind $ nub $ toList order
  where
    fromKind = \case
        SumsFileKind -> case sums of
            Just (file, entries) -> [(SumsFile file, sha) | (name, sha) <- entries, name == asset]
            Nothing -> []
        BodyLineKind -> [(BodyLine, sha) | (name, sha) <- body, name == asset]


-- | Why a file is not trusted.
data ChecksumError
    = -- | The sources give different checksums.
      SourcesDisagree (NonEmpty (ChecksumSource, Sha256))
    | -- | The sources agree, and the file is something else: its SHA-256,
      -- then the sources.
      Mismatch Sha256 (NonEmpty (ChecksumSource, Sha256))
    | -- | The file could not be read.
      Unhashable FileFailure
    deriving stock (Eq, Show)


-- | One line for a person.
describeChecksumError :: ChecksumError -> Text
describeChecksumError = \case
    SourcesDisagree sources -> "the checksum sources disagree: " <> listed sources
    Mismatch actual sources -> "the file's SHA-256 is " <> renderSha256 actual <> ", not " <> listed sources
    Unhashable failure -> "cannot hash: " <> describeFileFailure failure
  where
    listed = T.intercalate ", " . map (\(source, sha) -> renderSha256 sha <> " (" <> renderChecksumSource source <> ")") . toList


-- | Whether a file's SHA-256 is what every source says.
judge :: NonEmpty (ChecksumSource, Sha256) -> Sha256 -> Either ChecksumError ()
judge sources actual
    | any ((/= expected) . snd) sources = Left $ SourcesDisagree sources
    | actual /= expected = Left $ Mismatch actual sources
    | otherwise = Right ()
  where
    expected = snd $ NE.head sources


-- | A file whose SHA-256 matched every checksum source when it was read.
data Verified a = Verified
    { path :: a
    , sha :: Sha256
    , sources :: NonEmpty ChecksumSource
    }
    deriving stock (Eq, Show)


-- | Where the verified file is.
verifiedPath :: Verified a -> a
verifiedPath v = v.path


-- | Its SHA-256.
verifiedSha256 :: Verified a -> Sha256
verifiedSha256 v = v.sha


-- | The sources it matched.
verifiedSources :: Verified a -> NonEmpty ChecksumSource
verifiedSources v = v.sources


-- | Hash a file and judge it against the sources.
verifyFile :: (Files :> es) => NonEmpty (ChecksumSource, Sha256) -> FilePath -> Eff es (Either ChecksumError (Verified FilePath))
verifyFile sources path =
    hashFile path >>= \case
        Left failure -> pure $ Left $ Unhashable failure
        Right actual -> pure $ Verified path actual (fmap fst sources) <$ judge sources actual


-- | Move a verified file to a path where nothing is yet; it stays
-- verified.
promote :: (Files :> es) => Verified FilePath -> FilePath -> Eff es (Either FileFailure (Verified FilePath))
promote verified to =
    pathExists to >>= \case
        True -> pure $ Left $ FileFailure to AlreadyThere
        False -> fmap (const verified {path = to}) <$> moveFile verified.path to
