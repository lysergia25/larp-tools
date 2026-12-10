{- | What a snapshot holds, as typed facts: the release it is built on,
the commit, the shader cache label, the change list and the help-test
settings that apply. The notes, @BUILD.txt@ and the install text are
rendered from these alone ("LarpTools.Publish.Notes"); the facts are
gathered from git and the forge ("LarpTools.Publish.Changes") and kept
as @facts.json@ in the out folder and in the inputs commit.

Numbers are the host's ('ForgeNumber'); texts (titles, subjects, the
switches' words) are kept as they were read, and cleaned when rendered.
-}
module LarpTools.Publish.Facts
    ( Facts (..)
    , Change (..)
    , Extra (..)
    , Adds (..)
    , Switch (..)
    , SwitchKind (..)
    , changeNumber
    , retarget
    , encodeFacts
    , decodeFacts
    ) where

import Data.Aeson
    ( Value
    , eitherDecodeStrict
    , object
    , withObject
    , withText
    , (.:)
    , (.:?)
    , (.=)
    )
import Data.Aeson.Encode.Pretty (Config (..), Indent (..), defConfig, encodePretty')
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Data.Time (Day)
import Numeric.Natural (Natural)

import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T

import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), Sha, Tag (..), mkSha, renderSha)
import LarpTools.Publish.Markup (RepoSide (..))
import LarpTools.Release.Spec (CacheLabel (..))


-- | A snapshot's facts.
data Facts = Facts
    { release :: Tag
    -- ^ Upstream's release the snapshot is built on.
    , baseCommit :: Sha
    -- ^ The release's commit.
    , commit :: Sha
    -- ^ The snapshot: the played commit, then (in the out folder) the
    -- inputs commit on top of it.
    , snapshot :: BranchName
    , cache :: CacheLabel
    -- ^ Against the base release.
    , changes :: [Change]
    , switches :: [Switch]
    -- ^ The help-test settings of pull requests the snapshot carries:
    -- the undo ones, then the experiments.
    }
    deriving stock (Eq, Show)


-- | One line of the change list.
data Change
    = -- | An upstream branch play merged: its name, the commit merged, that
      -- commit's date, and how many commits it adds to the base release.
      UpstreamAt
        { name :: Text
        , at :: Sha
        , date :: Day
        , count :: Natural
        }
    | -- | An upstream pull request: its number and title, what this fork
      -- adds, and how many commits the line adds to the base release.
      PullChange
        { number :: ForgeNumber
        , title :: Text
        , extra :: Maybe Extra
        , adds :: Maybe Adds
        }
    | -- | A line about no pull request: its own commits' subjects, oldest
      -- first.
      ExtraChange (NonEmpty Text)
    deriving stock (Eq, Show)


-- | What a line adds to a pull request.
data Extra
    = -- | The subject of the line's tip, past the pull request's head.
      Plus Text
    | -- | Our hardening: so many commits, from the branch's last merge to
      -- its tip (on the fork).
      Hardening Natural Sha Sha
    deriving stock (Eq, Show)


-- | So many commits from the base release to a tip, on one side.
data Adds = Adds
    { count :: Natural
    , side :: RepoSide
    , tip :: Sha
    }
    deriving stock (Eq, Show)


-- | A help-test setting (a line of the switches file).
data Switch = Switch
    { kind :: SwitchKind
    , number :: ForgeNumber
    -- ^ The pull request it tests.
    , variable :: Text
    -- ^ @LARP_<NAME>@.
    , value :: Text
    }
    deriving stock (Eq, Show)


-- | What a setting does.
data SwitchKind
    = -- | Turns the pull request's change off; the area that may look
      -- wrong.
      Undo Text
    | -- | An opt-in experiment: what it does, and what to watch for.
      Try Text Text
    deriving stock (Eq, Show)


-- | The facts of the played commit, as the snapshot's tip (the inputs
-- commit on top of it) holds them.
retarget :: Sha -> Facts -> Facts
retarget tip Facts {release, baseCommit, snapshot, cache, changes, switches} =
    Facts {release, baseCommit, commit = tip, snapshot, cache, changes, switches}


-- | The pull request a change is about, if any.
changeNumber :: Change -> Maybe ForgeNumber
changeNumber = \case
    PullChange {number} -> Just number
    _ -> Nothing


-- | @facts.json@: two-space indents, keys in a fixed order, a final
-- newline.
encodeFacts :: Facts -> ByteString
encodeFacts facts = LBS.toStrict (encodePretty' config (factsJson facts)) <> "\n"
  where
    config = defConfig {confIndent = Spaces 2, confCompare = compare}


-- | Read @facts.json@.
decodeFacts :: ByteString -> Either String Facts
decodeFacts raw = eitherDecodeStrict raw >>= parseEither factsParser


factsJson :: Facts -> Value
factsJson f =
    object
        [ "release" .= f.release.unTag
        , "base_commit" .= renderSha f.baseCommit
        , "commit" .= renderSha f.commit
        , "snapshot" .= f.snapshot.unBranchName
        , "cache" .= cacheWire f.cache
        , "changes" .= map changeJson f.changes
        , "switches" .= map switchJson f.switches
        ]


factsParser :: Value -> Parser Facts
factsParser = withObject "Facts" $ \o ->
    Facts . Tag
        <$> o .: "release"
        <*> (o .: "base_commit" >>= sha)
        <*> (o .: "commit" >>= sha)
        <*> (BranchName <$> o .: "snapshot")
        <*> (o .: "cache" >>= withText "cache" cacheFromWire)
        <*> (o .: "changes" >>= traverse changeParser)
        <*> (o .: "switches" >>= traverse switchParser)


changeJson :: Change -> Value
changeJson = \case
    UpstreamAt {name, at, date, count} ->
        object ["kind" .= ("upstream-branch" :: Text), "name" .= name, "at" .= renderSha at, "date" .= date, "count" .= count]
    PullChange {number, title, extra, adds} ->
        object
            [ "kind" .= ("pull" :: Text)
            , "number" .= number.unForgeNumber
            , "title" .= title
            , "extra" .= fmap extraJson extra
            , "adds" .= fmap addsJson adds
            ]
    ExtraChange subjects -> object ["kind" .= ("extra" :: Text), "subjects" .= subjects]


changeParser :: Value -> Parser Change
changeParser = withObject "Change" $ \o ->
    o .: "kind" >>= \case
        "upstream-branch" -> UpstreamAt <$> o .: "name" <*> (o .: "at" >>= sha) <*> o .: "date" <*> o .: "count"
        "pull" ->
            PullChange . ForgeNumber
                <$> o .: "number"
                <*> o .: "title"
                <*> (o .: "extra" >>= traverse extraParser)
                <*> (o .: "adds" >>= traverse addsParser)
        "extra" -> ExtraChange <$> o .: "subjects"
        other -> fail $ "change kind: unknown value " <> show (other :: Text)


extraJson :: Extra -> Value
extraJson = \case
    Plus subject -> object ["plus" .= subject]
    Hardening n from to -> object ["hardening" .= n, "from" .= renderSha from, "to" .= renderSha to]


extraParser :: Value -> Parser Extra
extraParser = withObject "Extra" $ \o -> do
    plus <- o .:? "plus"
    case plus of
        Just subject -> pure $ Plus subject
        Nothing -> Hardening <$> o .: "hardening" <*> (o .: "from" >>= sha) <*> (o .: "to" >>= sha)


addsJson :: Adds -> Value
addsJson a = object ["count" .= a.count, "side" .= sideWire a.side, "tip" .= renderSha a.tip]


addsParser :: Value -> Parser Adds
addsParser = withObject "Adds" $ \o ->
    Adds <$> o .: "count" <*> (o .: "side" >>= withText "side" sideFromWire) <*> (o .: "tip" >>= sha)


switchJson :: Switch -> Value
switchJson s =
    object $
        [ "number" .= s.number.unForgeNumber
        , "variable" .= s.variable
        , "value" .= s.value
        ]
            <> case s.kind of
                Undo area -> ["undo" .= area]
                Try what watch -> ["try" .= what, "watch" .= watch]


switchParser :: Value -> Parser Switch
switchParser = withObject "Switch" $ \o -> do
    undo <- o .:? "undo"
    kind <- case undo of
        Just area -> pure $ Undo area
        Nothing -> Try <$> o .: "try" <*> o .: "watch"
    Switch kind . ForgeNumber <$> o .: "number" <*> o .: "variable" <*> o .: "value"


cacheWire :: CacheLabel -> Text
cacheWire = \case
    ProbablyNone -> "probably-none"
    PartialOrFull -> "partial-or-full"
    Full -> "full"


cacheFromWire :: Text -> Parser CacheLabel
cacheFromWire = \case
    "probably-none" -> pure ProbablyNone
    "partial-or-full" -> pure PartialOrFull
    "full" -> pure Full
    other -> fail $ "cache: unknown value " <> show other


sideWire :: RepoSide -> Text
sideWire = \case
    UpstreamSide -> "upstream"
    ForkSide -> "fork"


sideFromWire :: Text -> Parser RepoSide
sideFromWire = \case
    "upstream" -> pure UpstreamSide
    "fork" -> pure ForkSide
    other -> fail $ "side: unknown value " <> show other


sha :: Text -> Parser Sha
sha = either (fail . T.unpack) pure . mkSha
