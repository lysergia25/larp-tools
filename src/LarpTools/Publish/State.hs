{- | What the publish steps leave for the later ones, in the out folder's
@publish.env@: one @KEY=value@ line each (shell-quoted, so a shell can
@source@ it), rewritten whole by each step. The check step names the
snapshot; inputs records its commit; package what it zipped; release the
release's id. Names derived from these (the snapshot's branch, tag, zip
and title) are written for people and recomputed when read.
-}
module LarpTools.Publish.State
    ( State (..)
    , Play (..)
    , Shaders (..)
    , UpdateOf (..)
    , TesterOf (..)
    , Inputs (..)
    , Packaged (..)
    , stateNames
    , stateTesting
    , stateTestBuild
    , stateTestVersion
    , renderState
    , parseState
    , shellQuote
    ) where

import Data.Char (isAlphaNum)
import Data.Text (Text)
import Numeric.Natural (Natural)
import Text.Read (readMaybe)

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Forge.Package (PackageVersion (..))
import LarpTools.Forge.Release (ReleaseId (..))
import LarpTools.Forge.Types (BranchName (..), Sha, Tag (..), mkSha, renderSha)
import LarpTools.Publish.Notes (Testing (..))
import LarpTools.Publish.PlayList (Names (..), Stamp, mkStamp, renderStamp, snapshotNames)
import LarpTools.Publish.Tester (TestBuild (..), TestVersion, TesterName, parseTesterName, renderTestVersion, testVersion, testZipName, testerNameText)
import LarpTools.Release.Sha256 (Sha256, parseSha256, renderSha256)


-- | The steps' record.
data State = State
    { stamp :: Stamp
    , release :: Tag
    -- ^ Upstream's release the snapshot is built on.
    , played :: Sha
    -- ^ Play's commit.
    , baseCommit :: Sha
    , play :: Play
    , shaders :: Shaders
    , update :: Maybe UpdateOf
    -- ^ Set when the check ran with @--update@.
    , tester :: Maybe TesterOf
    -- ^ Set when the check ran with @--tester@: 'played' is then the
    -- installed build's commit.
    , inputs :: Maybe Inputs
    }
    deriving stock (Eq, Show)


-- | A test build: its name, and the branch the installed build was
-- built from.
data TesterOf = TesterOf
    { name :: TesterName
    , branch :: BranchName
    }
    deriving stock (Eq, Show)


-- | Whether the snapshot was played, and then the played install's
-- @larp.exe@ as the check step hashed it.
data Play
    = PlayedExe Sha256
    | NotPlayed
    deriving stock (Eq, Show)


-- | Whose compiled shaders the zip holds.
data Shaders
    = -- | The base release's: no shader input differs from it.
      Official
    | -- | The played install's.
      Built
    deriving stock (Eq, Show, Bounded, Enum)


-- | The release an update replaces the zip and body of: the snapshot
-- branch's tip and the tag's commit on the fork when the check ran, and
-- the release's id.
data UpdateOf = UpdateOf
    { oldTip :: Sha
    , tagCommit :: Sha
    , releaseId :: ReleaseId
    }
    deriving stock (Eq, Show)


-- | After the inputs step: the inputs commit (the snapshot's tip).
data Inputs = Inputs
    { commit :: Sha
    , packaged :: Maybe Packaged
    }
    deriving stock (Eq, Show)


-- | After the package step: the zip's @larp.exe@, the base release's
-- UPDATE zip's name; after the release step, the release's id.
data Packaged = Packaged
    { exeSha :: Sha256
    , officialZip :: Text
    , released :: Maybe ReleaseId
    }
    deriving stock (Eq, Show)


-- | The snapshot's names; a test build's are its branch, its version
-- (as the tag) and its zip.
stateNames :: State -> Names
stateNames s = case (s.tester, stateTestVersion s) of
    (Just t, Just v) ->
        Names
            { snapshot = t.branch
            , tag = Tag $ unPackageVersion (renderTestVersion v)
            , zipName = testZipName s.release v
            , title = "Test build " <> unPackageVersion (renderTestVersion v)
            }
    _ -> snapshotNames s.release s.stamp


-- | A test build's version.
stateTestVersion :: State -> Maybe TestVersion
stateTestVersion s = (\t -> testVersion t.name s.played) <$> s.tester


-- | What a test build's texts name.
stateTestBuild :: State -> Maybe TestBuild
stateTestBuild s = (\t -> TestBuild {branch = t.branch, commit = s.played}) <$> s.tester


-- | Whether the texts say the snapshot was not tested locally.
stateTesting :: State -> Testing
stateTesting s = case s.play of
    PlayedExe _ -> Played
    NotPlayed -> Unplayed


-- | The file's text.
renderState :: State -> Text
renderState s =
    T.unlines
        [ k <> "=" <> shellQuote v
        | (k, v) <-
            [ ("TIME", renderStamp s.stamp)
            , ("SNAPSHOT", names.snapshot.unBranchName)
            , ("TAG", names.tag.unTag)
            , ("RELEASE", s.release.unTag)
            , ("PLAYED", renderSha s.played)
            , ("BASE_COMMIT", renderSha s.baseCommit)
            , ("ZIP", names.zipName)
            , ("TITLE", names.title)
            , ("UNPLAYED", case s.play of NotPlayed -> "1"; PlayedExe _ -> "0")
            , ("PLAYED_EXE_SHA", case s.play of PlayedExe sha -> renderSha256 sha; NotPlayed -> "")
            , ("SHADERS", case s.shaders of Official -> "official"; Built -> "built")
            , ("UPDATE", maybe "0" (const "1") s.update)
            , ("OLD_TIP", maybe "" (renderSha . (.oldTip)) s.update)
            , ("TAG_COMMIT", maybe "" (renderSha . (.tagCommit)) s.update)
            , ("UPDATE_ID", maybe "" (showId . (.releaseId)) s.update)
            , ("TESTER", maybe "" (testerNameText . (.name)) s.tester)
            , ("TESTER_BRANCH", maybe "" ((.unBranchName) . (.branch)) s.tester)
            , ("COMMIT", maybe "" (renderSha . (.commit)) s.inputs)
            , ("EXE_SHA", maybe "" (renderSha256 . (.exeSha)) packaged)
            , ("OFFICIAL_ZIP", maybe "" (.officialZip) packaged)
            , ("RELEASE_ID", maybe "" showId (packaged >>= (.released)))
            ]
        ]
  where
    names = stateNames s
    packaged = s.inputs >>= (.packaged)
    showId rid = T.pack $ show rid.unReleaseId


-- | Read the file; 'Left' names the key at fault.
parseState :: Text -> Either Text State
parseState text = do
    kv <- fmap Map.fromList $ traverse line $ filter (not . T.null . T.strip) $ T.lines text
    let get' k = maybe (Left $ "no " <> k) Right $ Map.lookup k kv
        opt k = case Map.lookup k kv of
            Nothing -> Right Nothing
            Just "" -> Right Nothing
            Just v -> Right $ Just v
        sha' k = get' k >>= shaOf k
        optSha k = opt k >>= traverse (shaOf k)
    stamp <- get' "TIME" >>= mkStamp
    release <- Tag <$> get' "RELEASE"
    played <- sha' "PLAYED"
    baseCommit <- sha' "BASE_COMMIT"
    play <-
        get' "UNPLAYED" >>= \case
            "1" -> Right NotPlayed
            "0" -> get' "PLAYED_EXE_SHA" >>= fmap PlayedExe . sha256Of "PLAYED_EXE_SHA"
            other -> Left $ "UNPLAYED is " <> other
    shaders <-
        get' "SHADERS" >>= \case
            "official" -> Right Official
            "built" -> Right Built
            other -> Left $ "SHADERS is '" <> other <> "', not official or built"
    update <-
        get' "UPDATE" >>= \case
            "0" -> Right Nothing
            "1" -> fmap Just $ UpdateOf <$> sha' "OLD_TIP" <*> sha' "TAG_COMMIT" <*> (get' "UPDATE_ID" >>= idOf "UPDATE_ID")
            other -> Left $ "UPDATE is " <> other
    tester <-
        (,) <$> opt "TESTER" <*> opt "TESTER_BRANCH" >>= \case
            (Nothing, Nothing) -> Right Nothing
            (Just n, Just b) -> do
                name <- either (\why -> Left $ "TESTER: " <> why) Right $ parseTesterName n
                Right $ Just TesterOf {name, branch = BranchName b}
            _ -> Left "TESTER and TESTER_BRANCH go together"
    commit <- optSha "COMMIT"
    exe <- opt "EXE_SHA" >>= traverse (sha256Of "EXE_SHA")
    officialZip <- opt "OFFICIAL_ZIP"
    released <- opt "RELEASE_ID" >>= traverse (idOf "RELEASE_ID")
    packaged <- case (exe, officialZip) of
        (Just e, Just z) -> Right $ Just Packaged {exeSha = e, officialZip = z, released}
        (Nothing, Nothing) -> Right Nothing
        _ -> Left "EXE_SHA and OFFICIAL_ZIP go together"
    inputs <- case (commit, packaged) of
        (Just c, p) -> Right $ Just Inputs {commit = c, packaged = p}
        (Nothing, Nothing) -> Right Nothing
        (Nothing, Just _) -> Left "a packaged snapshot without COMMIT"
    pure State {stamp, release, played, baseCommit, play, shaders, update, tester, inputs}
  where
    line l = case T.breakOn "=" l of
        (k, rest) | Just v <- T.stripPrefix "=" rest -> (k,) <$> unquote v
        _ -> Left $ "not KEY=value: " <> l
    shaOf k v = either (const $ Left $ k <> " is not a commit id: " <> v) Right $ mkSha v
    sha256Of k v = either (const $ Left $ k <> " is not a SHA-256: " <> v) Right $ parseSha256 v
    idOf :: Text -> Text -> Either Text ReleaseId
    idOf k v = maybe (Left $ k <> " is not a release id: " <> v) (Right . ReleaseId) (readMaybe (T.unpack v) :: Maybe Natural)


-- | A value as a shell reads it back: as it is when it holds only safe
-- characters, else in single quotes.
shellQuote :: Text -> Text
shellQuote v
    | not (T.null v) && T.all safe v = v
    | otherwise = "'" <> T.replace "'" "'\\''" v <> "'"
  where
    safe c = (isAlphaNum c && c < '\128') || c `elem` ("_./:=+@-" :: String)


-- | 'shellQuote' undone.
unquote :: Text -> Either Text Text
unquote v
    | Just rest <- T.stripPrefix "'" v = go rest
    | T.all (\c -> c /= '\'' && c /= ' ') v = Right v
    | otherwise = Left $ "not a quoted value: " <> v
  where
    go rest = case T.breakOn "'" rest of
        (chunk, "'") -> Right chunk
        (chunk, after)
            | Just more <- T.stripPrefix "'\\''" after -> ((chunk <> "'") <>) <$> go more
            | otherwise -> Left $ "not a quoted value: " <> v
