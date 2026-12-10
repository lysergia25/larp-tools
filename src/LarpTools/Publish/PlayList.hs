{- | The play list (@play-branches.txt@): the @base:@ line, then the refs
play merges, in order, one per line (@#@ starts a comment). This module
reads it, names the official release the base is, matches the list
against the merges play holds, and names a snapshot's branch, tag, zip
and title. All pure.

A base is a release tag (@vX.Y.Z-linux[-suffix]@), an official Linux
release branch (@upstream/release/linux-vX.Y.Z[-suffix]@, whose release
is @vX.Y.Z-linux[-suffix]@), or such a branch pinned to the released
commit, which names its release:
@upstream/release/linux-vX.Y.Z[-suffix]\@<commit> release vX.Y.Z[-suffix]@
(same X.Y.Z). A ref line may be pinned too: @<ref>\@<commit>@, the commit
play took.
-}
module LarpTools.Publish.PlayList
    ( -- * The list
      PlayList (..)
    , Base (..)
    , ListLine (..)
    , parsePlayList

      -- * The base's release
    , BaseRelease (..)
    , baseRelease

      -- * Play's merges
    , Merge (..)
    , playMerges
    , matchList

      -- * Names
    , Stamp
    , mkStamp
    , renderStamp
    , stampDay
    , stampTime
    , stampAt
    , Names (..)
    , snapshotNames
    , linuxName
    ) where

import Data.Char (isDigit, isHexDigit, isLower)
import Data.Text (Text)
import Data.Time (Day, UTCTime (..), defaultTimeLocale, formatTime, parseTimeM)

import Data.Text qualified as T

import LarpTools.Forge.Types (BranchName (..), Sha, Tag (..), renderSha, shortSha)


-- | The list's lines that mean something.
data PlayList = PlayList
    { base :: Base
    , lines :: [ListLine]
    -- ^ The refs play merges, in order.
    }
    deriving stock (Eq, Show)


-- | The base line's ref.
data Base
    = -- | A ref as it is (a release branch or a release tag).
      BaseRef Text
    | -- | A release branch pinned to a commit, and the release it names.
      BasePinned Text Text Tag
    deriving stock (Eq, Show)


-- | One ref play merges; a pinned one names the commit play took.
data ListLine = ListLine
    { ref :: Text
    , pin :: Maybe Text
    }
    deriving stock (Eq, Show)


-- | Read the list: one @base:@ line, every other non-empty line (after
-- comments are cut) a ref.
parsePlayList :: Text -> Either Text PlayList
parsePlayList text = do
    let active = filter (not . T.null) $ map (T.strip . T.takeWhile (/= '#')) $ T.lines text
        (bases, refs) = foldr sortLine ([], []) active
        sortLine line (bs, rs) = case T.stripPrefix "base:" line of
            Just rest -> (T.strip rest : bs, rs)
            Nothing -> (bs, line : rs)
    raw <- case bases of
        [one] -> Right one
        [] -> Left "no base: line in the list"
        _ -> Left "more than one base: line in the list"
    base <- parseBase raw
    pure PlayList {base, lines = map listLine refs}
  where
    listLine line = case T.breakOnEnd "@" line of
        ("", _) -> ListLine {ref = line, pin = Nothing}
        (withAt, pin) -> ListLine {ref = T.dropEnd 1 withAt, pin = Just pin}


-- | The base line's words.
parseBase :: Text -> Either Text Base
parseBase raw = case T.words raw of
    [] -> Left "empty base: line in the list"
    [ref]
        | "@" `T.isInfixOf` ref -> Left "a pinned base names its release: base: <branch>@<commit> release <tag>"
        | otherwise -> Right $ BaseRef ref
    ref : rest
        | (withAt, pin) <- T.breakOnEnd "@" ref
        , not (T.null withAt) -> do
            if T.length pin >= 7 && T.length pin <= 40 && T.all (\c -> isHexDigit c && (isDigit c || isLower c)) pin
                then Right ()
                else Left $ "the base's pinned commit '" <> pin <> "' is not a hex commit id"
            case rest of
                ["release", tag] -> Right $ BasePinned (T.dropEnd 1 withAt) pin (Tag tag)
                _ -> Left "a pinned base names its release: base: <branch>@<commit> release <tag>"
        | otherwise ->
            Left $ "the base line has words after its ref: '" <> T.unwords rest <> "' (release <tag> goes with a pinned base)"


-- | The official release a base is, and how to find its commit.
data BaseRelease
    = -- | The release's tag; the ref to resolve (the release branch, or
      -- @refs/tags/<tag>@), which must be the tag's commit.
      TagRelease Tag Text
    | -- | The release's tag; the branch and the pinned commit, which must
      -- be on it.
      PinnedRelease Tag Text Text
    deriving stock (Eq, Show)


-- | The release a base names, or why it names none.
baseRelease :: Base -> Either Text BaseRelease
baseRelease = \case
    BasePinned branch pin release -> case releaseBranch branch of
        Just (version, _) -> case versionTag release.unTag of
            Just (v, suffix) | v == version && validSuffix suffix -> Right $ PinnedRelease release branch pin
            _ ->
                Left $
                    "the release "
                        <> release.unTag
                        <> " is not a v"
                        <> version
                        <> " release tag (vX.Y.Z[-suffix]) for the base "
                        <> branch
        Nothing -> Left $ "the pinned base " <> branch <> " is not an official Linux release branch (upstream/release/linux-vX.Y.Z[-suffix])"
    BaseRef ref
        | Just (version, suffix) <- releaseBranch ref -> Right $ TagRelease (Tag $ "v" <> version <> "-linux" <> suffix) ref
        | Just (_, rest) <- versionTag ref
        , Just suffix <- T.stripPrefix "-linux" rest
        , validSuffix suffix ->
            Right $ TagRelease (Tag ref) ("refs/tags/" <> ref)
        | otherwise ->
            Left $
                "the base "
                    <> ref
                    <> " is not an official Linux release branch (upstream/release/linux-vX.Y.Z[-suffix]) or release tag (vX.Y.Z-linux[-suffix])"
  where
    releaseBranch ref = do
        rest <- T.stripPrefix "upstream/release/linux-v" ref
        let (version, suffix) = versionPrefix rest
        if not (T.null version) && validSuffix suffix then Just (version, suffix) else Nothing
    versionTag tag = do
        rest <- T.stripPrefix "v" tag
        let (version, after) = versionPrefix rest
        if T.null version then Nothing else Just (version, after)
    -- X.Y.Z (digits each), and what follows.
    versionPrefix text = case T.splitOn "." (T.takeWhile (\c -> isDigit c || c == '.') text) of
        x : y : z : _
            | all (\p -> not (T.null p) && T.all isDigit p) [x, y, z'] ->
                let version = T.intercalate "." [x, y, z'] in (version, T.drop (T.length version) text)
          where
            z' = T.takeWhile isDigit z
        _ -> ("", text)
    -- Empty, or -[0-9A-Za-z.]+.
    validSuffix = \case
        "" -> True
        s
            | Just body <- T.stripPrefix "-" s -> not (T.null body) && T.all (\c -> isDigit c || c `elem` ['A' .. 'Z'] || c `elem` ['a' .. 'z'] || c == '.') body
            | otherwise -> False


-- | One merge on play's first-parent line: the ref its subject names, and
-- the commit it merged.
data Merge = Merge
    { ref :: Text
    , merged :: Sha
    }
    deriving stock (Eq, Show)


-- | Play's merges from its first-parent line (oldest first: each
-- commit's parents and subject). Every commit there must be a play
-- merge: @Merge <ref> Into <branch>@ with two parents.
playMerges :: Sha -> [([Sha], Text)] -> Either Text [Merge]
playMerges commit = traverse one
  where
    one (parents, subject) = case (parents, T.words subject) of
        ([_, merged], ["Merge", ref, "Into", _]) -> Right Merge {ref, merged}
        _ -> Left $ shortSha commit <> " has a first-parent commit that is not a play merge: " <> subject


-- | The list's refs are, in order, the refs play merged; each pin (as
-- the repository resolves it) is the commit merged.
matchList :: Sha -> PlayList -> [Merge] -> [Maybe Sha] -> Either Text ()
matchList commit list merges pins
    | map (.ref) list.lines /= map (.ref) merges =
        Left $
            "the list ("
                <> orNothing (map (.ref) list.lines)
                <> ") is not what "
                <> shortSha12
                <> " merged ("
                <> orNothing (map (.ref) merges)
                <> ")"
    | otherwise = mapM_ pinned $ zip3 list.lines merges pins
  where
    shortSha12 = T.take 12 $ renderSha commit
    orNothing = \case
        [] -> "nothing"
        refs -> T.intercalate ", " refs
    pinned (line, m, resolved) = case (line.pin, resolved) of
        (Nothing, _) -> Right ()
        (Just _, Just sha) | sha == m.merged -> Right ()
        (Just pin, _) -> Left $ shortSha12 <> " merged " <> line.ref <> " at " <> T.take 12 (renderSha m.merged) <> ", not at the list's pin " <> pin


-- | A snapshot's time: @YYYYMMDDTHHMMSSZ@, UTC.
newtype Stamp = Stamp UTCTime
    deriving stock (Eq, Show)


-- | Read a stamp.
mkStamp :: Text -> Either Text Stamp
mkStamp raw = maybe (Left $ "bad time " <> raw <> " (YYYYMMDDTHHMMSSZ)") (Right . Stamp) $ do
    if T.length raw == 16 then Just () else Nothing
    parseTimeM False defaultTimeLocale "%Y%m%dT%H%M%SZ" (T.unpack raw)


-- | A time as a stamp (whole seconds).
renderStamp :: Stamp -> Text
renderStamp (Stamp t) = T.pack $ formatTime defaultTimeLocale "%Y%m%dT%H%M%SZ" t


-- | The stamp's day.
stampDay :: Stamp -> Day
stampDay (Stamp t) = utctDay t


-- | The stamp's time.
stampTime :: Stamp -> UTCTime
stampTime (Stamp t) = t


-- | A time as a stamp, to the second.
stampAt :: UTCTime -> Stamp
stampAt t = Stamp t {utctDayTime = fromInteger $ floor $ utctDayTime t}


-- | A snapshot's names.
data Names = Names
    { snapshot :: BranchName
    , tag :: Tag
    , zipName :: Text
    , title :: Text
    }
    deriving stock (Eq, Show)


-- | The names of a snapshot of a release at a time. Ours say Linux even
-- when the release's tag does not (v1.3.0 is upstream's tag for every
-- platform); links to the release keep its tag.
snapshotNames :: Tag -> Stamp -> Names
snapshotNames release stamp =
    Names
        { snapshot = BranchName $ "play-" <> time
        , tag = Tag $ "unofficial-" <> name <> "." <> time
        , zipName = "larp-unofficial-" <> name <> "." <> time <> "-UPDATE.zip"
        , title = "Update for " <> shown <> " (unofficial build, " <> T.pack (show $ stampDay stamp) <> ")"
        }
  where
    time = renderStamp stamp
    linux = "linux" `T.isInfixOf` release.unTag
    name = linuxName release
    shown = if linux then release.unTag else release.unTag <> " Linux"


-- | A release's tag as our names give it: saying Linux, as @v1.3.0-linux@
-- for upstream's @v1.3.0@.
linuxName :: Tag -> Text
linuxName release
    | "linux" `T.isInfixOf` release.unTag = release.unTag
    | otherwise = release.unTag <> "-linux"
