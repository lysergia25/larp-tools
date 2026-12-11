{- | @larp-tools release create|update|verify@: our release of a snapshot
on the fork, made or changed only when it is safe to, and proven to have
landed as planned.

- @create@: no release and no tag of that name yet, and the snapshot
  branch at the inputs commit; then the release is created (published,
  not a pre-release, its tag made by the forge at the branch), the zip
  uploaded, and everything read back.
- @update@: the release and its tag exist; the snapshot branch is at the
  new inputs commit; the tag's commit is an ancestor of it; and the two
  trees are the same outside the inputs folder (play did not change). Then
  the new zip is uploaded first (a failed upload leaves the release as it
  was), the other assets deleted, the title and body replaced, and
  everything read back, the tag still at its commit.
- @verify@: the read-back only.

The read-back compares tag, title, body, author, the flags, the one
asset's name and size, the downloaded asset's SHA-256 with the local
zip's, @releases/latest@, and the tag's commit ('compareRelease'). No
write is retried; after a failure past the first write the error names
the release and what is left, and nothing is deleted to undo it.

Every decision is pure ('planCreate', 'planUpdateRefs', 'planUpdate',
'compareRelease'); the commands gather, decide, then carry out.
-}
module LarpTools.Release.Publish
    ( -- * Inputs and outcomes
      Wanted (..)
    , CreateInput (..)
    , UpdateInput (..)
    , Outcome (..)
    , releaseCreate
    , releaseUpdate
    , releaseVerify
    , renderReleaseOutcome

      -- * Decisions
    , LocalZip (..)
    , CreateFacts (..)
    , planCreate
    , RefFacts (..)
    , planUpdateRefs
    , GitFacts (..)
    , UpdatePlan (..)
    , planUpdate
    , Expected (..)
    , Observed (..)
    , Mismatch (..)
    , compareRelease
    , normalizeNotes

      -- * Errors
    , ReleaseError (..)
    , Written (..)
    , describeReleaseError
    , releaseExitCode
    ) where

import Control.Monad (forM_)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT, throwE)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Numeric.Natural (Natural)
import System.FilePath (takeFileName)

import Data.Text qualified as T

import LarpTools.Files (FileFailure, Files, describeFileFailure, fileSize, hashFile)
import LarpTools.Forge.Effect.Downloads (Downloads, hashDownload)
import LarpTools.Forge.Effect.Refs (Refs, getBranchCommit, getTagCommit)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites, createRelease, deleteAsset, editRelease, uploadAsset)
import LarpTools.Forge.Effect.Releases (Releases, getLatestRelease, getReleaseByTag)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Http (describeDownloadFailure, mkDownloadUrl)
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
import LarpTools.Forge.Types
    ( BaseUrl
    , BranchName (..)
    , Login (..)
    , RepoRef
    , Sha
    , Tag (..)
    , renderBaseUrl
    , renderRepoRef
    , renderSha
    )
import LarpTools.Git (Git, GitFailure, describeGitFailure, isAncestor, sameTreeOutside)
import LarpTools.Release.Sha256 (Sha256, renderSha256)


-- | What the release must be, whichever command runs.
data Wanted = Wanted
    { fork :: RepoRef
    , author :: Login
    -- ^ Who must have made it: the configured git user, whose token writes.
    , tag :: Tag
    , title :: Text
    , body :: Text
    , zipFile :: FilePath
    -- ^ The release's one asset, uploaded under its file name.
    , commit :: Sha
    -- ^ @create@: the inputs commit, where the branch and the new tag
    -- must be. @update@: the new inputs commit, where the branch must be.
    -- @verify@: the tag's commit.
    }
    deriving stock (Eq, Show)


-- | @create@'s input.
data CreateInput = CreateInput
    { wanted :: Wanted
    , branch :: BranchName
    -- ^ The snapshot branch the forge makes the tag at.
    }
    deriving stock (Eq, Show)


-- | @update@'s input.
data UpdateInput = UpdateInput
    { wanted :: Wanted
    , branch :: BranchName
    , repoDir :: FilePath
    -- ^ A local repository holding both commits, for the git checks.
    , inputsDir :: Text
    -- ^ The one folder whose contents may differ between the tag's commit
    -- and the new one.
    , expectedId :: Maybe ReleaseId
    -- ^ When given, the release must still be this one.
    }
    deriving stock (Eq, Show)


-- | How a run ended without an error.
data Outcome
    = Created Release
    | -- | The release after; the new asset; the old ones deleted.
      Updated Release AssetId [AssetId]
    | Verified Release
    deriving stock (Eq, Show)


-- | The local zip as the read-back compares it.
data LocalZip = LocalZip
    { name :: AssetName
    , size :: Natural
    , sha :: Sha256
    }
    deriving stock (Eq, Show)


-- | What @create@ checks before writing.
data CreateFacts = CreateFacts
    { existing :: Maybe Release
    , tagCommit :: Maybe Sha
    , branchCommit :: Maybe Sha
    }
    deriving stock (Eq, Show)


-- | The release to create, or why not: no release or tag of the name yet,
-- and the branch at the inputs commit.
planCreate :: CreateInput -> CreateFacts -> Either ReleaseError NewRelease
planCreate input facts = case (facts.existing, facts.tagCommit, facts.branchCommit) of
    (Just r, _, _) -> Left $ ReleaseExists r.releaseId
    (_, Just c, _) -> Left $ TagExists c
    (_, _, Nothing) -> Left $ BranchMissing input.branch
    (_, _, Just c)
        | c /= input.wanted.commit -> Left $ BranchNotAt input.branch c input.wanted.commit
    _ ->
        Right
            NewRelease
                { tag = input.wanted.tag
                , target = input.branch
                , title = input.wanted.title
                , body = input.wanted.body
                , channel = Stable
                }


-- | What @update@ checks on the forge first.
data RefFacts = RefFacts
    { release :: Maybe Release
    , tagCommit :: Maybe Sha
    , branchCommit :: Maybe Sha
    }
    deriving stock (Eq, Show)


-- | The release and the tag's commit to go on with: the release exists
-- (and is the expected one), the tag exists, the branch is at the new
-- inputs commit.
planUpdateRefs :: UpdateInput -> RefFacts -> Either ReleaseError (Release, Sha)
planUpdateRefs input facts = case (facts.release, facts.tagCommit, facts.branchCommit) of
    (Nothing, _, _) -> Left NoRelease
    (Just r, _, _)
        | Just expected <- input.expectedId
        , expected /= r.releaseId ->
            Left $ NotTheRelease expected r.releaseId
    (_, Nothing, _) -> Left NoTag
    (_, _, Nothing) -> Left $ BranchMissing input.branch
    (_, _, Just c)
        | c /= input.wanted.commit -> Left $ BranchNotAt input.branch c input.wanted.commit
    (Just r, Just tagCommit, _) -> Right (r, tagCommit)


-- | What git says about the tag's commit and the new one.
data GitFacts = GitFacts
    { tagIsAncestor :: Bool
    , sameTree :: Bool
    -- ^ Outside the inputs folder.
    }
    deriving stock (Eq, Show)


-- | The writes of an update.
data UpdatePlan = UpdatePlan
    { releaseId :: ReleaseId
    , tagCommit :: Sha
    , oldAssets :: [AssetId]
    , edit :: ReleaseEdit
    }
    deriving stock (Eq, Show)


-- | The update to carry out, or why not: the tag's commit must be an
-- ancestor of the new inputs commit, and play's tree unchanged.
planUpdate :: UpdateInput -> Release -> Sha -> GitFacts -> Either ReleaseError UpdatePlan
planUpdate input release tagCommit git
    | not git.tagIsAncestor = Left $ NotAnAncestor tagCommit input.wanted.commit
    | not git.sameTree = Left $ PlayChanged tagCommit input.wanted.commit
    | otherwise =
        Right
            UpdatePlan
                { releaseId = release.releaseId
                , tagCommit
                , oldAssets = map (.assetId) release.assets
                , edit = ReleaseEdit {title = input.wanted.title, body = input.wanted.body}
                }


-- | What the read-back must find.
data Expected = Expected
    { tag :: Tag
    , title :: Text
    , body :: Text
    , author :: Login
    , asset :: LocalZip
    , tagCommit :: Sha
    }
    deriving stock (Eq, Show)


-- | What the read-back found.
data Observed = Observed
    { release :: Release
    , downloaded :: Maybe Sha256
    -- ^ The SHA-256 of the one asset, downloaded, when the release holds
    -- exactly one asset of the zip's name.
    , latest :: Maybe Tag
    -- ^ The tag of the release the forge marks Latest, if any.
    , tagCommit :: Sha
    }
    deriving stock (Eq, Show)


-- | One way the release differs from what was planned.
data Mismatch
    = TagIs Tag
    | TitleIs Text
    | BodyDiffers
    | AuthorIs Login
    | IsDraft
    | IsPreRelease
    | -- | The assets, by name and size, when they are not just the zip;
      -- then the zip's.
      AssetsAre [(AssetName, Natural)] (AssetName, Natural)
    | -- | The downloaded asset's SHA-256, when it is not the zip's.
      DownloadIs Sha256
    | -- | Not the Latest release; the one that is, if any.
      NotLatest (Maybe Tag)
    | -- | The tag names another commit.
      TagAt Sha
    deriving stock (Eq, Show)


-- | Everything the read-back finds wrong; empty when it is as planned.
-- Bodies compare after 'normalizeNotes'.
compareRelease :: Expected -> Observed -> [Mismatch]
compareRelease expected observed =
    concat
        [ [TagIs r.tag | r.tag /= expected.tag]
        , [TitleIs r.title | r.title /= expected.title]
        , [BodyDiffers | normalizeNotes r.body /= normalizeNotes expected.body]
        , [AuthorIs r.author | r.author /= expected.author]
        , [IsDraft | r.publication /= Published]
        , [IsPreRelease | r.channel /= Stable]
        , [AssetsAre found zipEntry | found /= [zipEntry]]
        , case observed.downloaded of
            Just sha | sha /= expected.asset.sha -> [DownloadIs sha]
            _ -> []
        , [NotLatest observed.latest | observed.latest /= Just expected.tag]
        , [TagAt observed.tagCommit | observed.tagCommit /= expected.tagCommit]
        ]
  where
    r = observed.release
    found = [(a.name, a.size) | a <- r.assets]
    zipEntry = (expected.asset.name, expected.asset.size)


-- | A body as compared: the forge may hand it back with CRLF line ends,
-- and trailing white space at the end does not count.
normalizeNotes :: Text -> Text
normalizeNotes = T.stripEnd . T.replace "\r\n" "\n"


-- | Create the release, upload the zip, read back.
releaseCreate
    :: (Releases :> es, Refs :> es, ReleaseWrites :> es, Downloads :> es, Files :> es)
    => CreateInput
    -> Eff es (Either ReleaseError Outcome)
releaseCreate input = runExceptT $ do
    let w = input.wanted
    local <- localZip w.zipFile
    facts <-
        CreateFacts
            <$> absentOk (getReleaseByTag w.fork w.tag)
            <*> absentOk (getTagCommit w.fork w.tag)
            <*> absentOk (getBranchCommit w.fork input.branch)
    new <- except $ planCreate input facts
    created <- api CreateFailed $ createRelease w.fork new
    let rid = created.releaseId
    _ <- api (UploadFailed rid local.name) $ uploadAsset w.fork rid local.name w.zipFile
    observed <- readBack (Written rid) w
    case compareRelease (expectedOf w local w.commit) observed of
        [] -> pure $ Created observed.release
        ms -> throwE $ ReadBackDiffers (Written rid) ms


-- | Upload the new zip, delete the other assets, replace the title and
-- body, read back.
releaseUpdate
    :: (Releases :> es, Refs :> es, ReleaseWrites :> es, Downloads :> es, Files :> es, Git :> es)
    => UpdateInput
    -> Eff es (Either ReleaseError Outcome)
releaseUpdate input = runExceptT $ do
    let w = input.wanted
    local <- localZip w.zipFile
    refs <-
        RefFacts
            <$> absentOk (getReleaseByTag w.fork w.tag)
            <*> absentOk (getTagCommit w.fork w.tag)
            <*> absentOk (getBranchCommit w.fork input.branch)
    (release, tagCommit) <- except $ planUpdateRefs input refs
    git <-
        GitFacts
            <$> gitFact (isAncestor input.repoDir tagCommit w.commit)
            <*> gitFact (sameTreeOutside input.repoDir tagCommit w.commit [input.inputsDir])
    plan <- except $ planUpdate input release tagCommit git
    let rid = plan.releaseId
    added <- api (UpdateUploadFailed rid local.name) $ uploadAsset w.fork rid local.name w.zipFile
    let others = filter (/= added.assetId) plan.oldAssets
    forM_ (zip [0 :: Int ..] others) $ \(i, old) ->
        api (DeleteFailed rid added.assetId old (drop i others)) $ deleteAsset w.fork rid old
    _ <- api (EditFailed rid added.assetId) $ editRelease w.fork rid plan.edit
    observed <- readBack (Changed rid) w
    case compareRelease (expectedOf w local tagCommit) observed of
        [] -> pure $ Updated observed.release added.assetId others
        ms -> throwE $ ReadBackDiffers (Changed rid) ms


-- | Read back only.
releaseVerify
    :: (Releases :> es, Refs :> es, Downloads :> es, Files :> es)
    => Wanted
    -> Eff es (Either ReleaseError Outcome)
releaseVerify w = runExceptT $ do
    local <- localZip w.zipFile
    observed <- readBack Unwritten w
    case compareRelease (expectedOf w local w.commit) observed of
        [] -> pure $ Verified observed.release
        ms -> throwE $ ReadBackDiffers Unwritten ms


-- | The read-back's expectations.
expectedOf :: Wanted -> LocalZip -> Sha -> Expected
expectedOf w local tagCommit =
    Expected {tag = w.tag, title = w.title, body = w.body, author = w.author, asset = local, tagCommit}


-- | The local zip's name, size and SHA-256.
localZip :: (Files :> es) => FilePath -> ExceptT ReleaseError (Eff es) LocalZip
localZip path = do
    size <- ExceptT $ either (Left . LocalZipUnreadable) Right <$> fileSize path
    sha <- ExceptT $ either (Left . LocalZipUnreadable) Right <$> hashFile path
    pure LocalZip {name = AssetName $ T.pack $ takeFileName path, size, sha}


-- | The release by its tag, its one asset downloaded and hashed (when it
-- has exactly one, of the zip's name), the Latest release's tag, and the
-- tag's commit.
readBack
    :: (Releases :> es, Refs :> es, Downloads :> es)
    => Written
    -> Wanted
    -> ExceptT ReleaseError (Eff es) Observed
readBack written w = do
    release <- api (ReadBackUnreadable written . describeApiFailure) $ getReleaseByTag w.fork w.tag
    downloaded <- case release.assets of
        [one]
            | one.name.unAssetName == T.pack (takeFileName w.zipFile) -> do
                url <- except $ either (Left . ReadBackUnreadable written) Right $ mkDownloadUrl one.download
                fmap Just $ ExceptT $ either (Left . ReadBackUnreadable written . describeDownloadFailure) Right <$> hashDownload url
        _ -> pure Nothing
    latest <- fmap (fmap (.tag)) $ ExceptT $ either (Left . ReadBackUnreadable written . describeApiFailure) Right <$> absentAsNothing (getLatestRelease w.fork)
    tagCommit <- api (ReadBackUnreadable written . describeApiFailure) $ getTagCommit w.fork w.tag
    pure Observed {release, downloaded, latest, tagCommit}


-- | A forge call whose failure is the given error.
api :: (ApiFailure -> ReleaseError) -> Eff es (Either ApiFailure a) -> ExceptT ReleaseError (Eff es) a
api wrap call = ExceptT $ either (Left . wrap) Right <$> call


-- | A read where 'NotFound' is an answer ('Nothing'); other failures
-- stop the run before anything is written.
absentOk :: Eff es (Either ApiFailure a) -> ExceptT ReleaseError (Eff es) (Maybe a)
absentOk call = ExceptT $ either (Left . Unreadable) Right <$> absentAsNothing call


absentAsNothing :: Eff es (Either ApiFailure a) -> Eff es (Either ApiFailure (Maybe a))
absentAsNothing call =
    call >>= \case
        Right a -> pure $ Right $ Just a
        Left (NotFound _) -> pure $ Right Nothing
        Left other -> pure $ Left other


-- | A git answer; a failure stops the run before anything is written.
gitFact :: Eff es (Either GitFailure Bool) -> ExceptT ReleaseError (Eff es) Bool
gitFact call = ExceptT $ either (Left . GitUnreadable) Right <$> call


-- | Whether, and how, the release was written before a failure.
data Written
    = -- | Nothing was written (@verify@).
      Unwritten
    | -- | @create@ made this release.
      Written ReleaseId
    | -- | @update@ changed this release.
      Changed ReleaseId
    deriving stock (Eq, Show)


-- | Why a command stopped.
data ReleaseError
    = -- | The local zip cannot be read.
      LocalZipUnreadable FileFailure
    | -- | A read before any write failed.
      Unreadable ApiFailure
    | GitUnreadable GitFailure
    | -- | @create@: a release of the tag exists already.
      ReleaseExists ReleaseId
    | -- | @create@: the tag exists already, at this commit.
      TagExists Sha
    | BranchMissing BranchName
    | -- | The branch is at the first commit, not the second.
      BranchNotAt BranchName Sha Sha
    | -- | @update@: no release of the tag.
      NoRelease
    | -- | @update@: the release of the tag is not the expected one.
      NotTheRelease ReleaseId ReleaseId
    | -- | @update@: the release has no tag.
      NoTag
    | -- | @update@: the tag's commit is not an ancestor of the new one.
      NotAnAncestor Sha Sha
    | -- | @update@: the trees differ outside the inputs folder.
      PlayChanged Sha Sha
    | -- | The create request failed; the release may still exist.
      CreateFailed ApiFailure
    | -- | The release exists; the upload failed.
      UploadFailed ReleaseId AssetName ApiFailure
    | -- | @update@: the new zip's upload failed; nothing else was sent.
      UpdateUploadFailed ReleaseId AssetName ApiFailure
    | -- | @update@: the new asset is up; deleting an old one failed: the
      -- new asset, the one that failed, and the old ones still there.
      DeleteFailed ReleaseId AssetId AssetId [AssetId] ApiFailure
    | -- | @update@: the assets are replaced; the title and body are not.
      EditFailed ReleaseId AssetId ApiFailure
    | ReadBackUnreadable Written Text
    | ReadBackDiffers Written [Mismatch]
    deriving stock (Eq, Show)


-- | The exit code: 1 nothing was written and a read failed, or @verify@
-- found the release differs; 3 a check refused before any write; 5 a
-- write happened (or may have) and the release is not as planned: fix it
-- by hand. (2, usage and config, is Main's.)
releaseExitCode :: ReleaseError -> Int
releaseExitCode = \case
    LocalZipUnreadable _ -> 1
    Unreadable _ -> 1
    GitUnreadable _ -> 1
    ReleaseExists _ -> 3
    TagExists _ -> 3
    BranchMissing _ -> 3
    BranchNotAt {} -> 3
    NoRelease -> 3
    NotTheRelease _ _ -> 3
    NoTag -> 3
    NotAnAncestor _ _ -> 3
    PlayChanged _ _ -> 3
    CreateFailed _ -> 5
    UploadFailed {} -> 5
    UpdateUploadFailed {} -> 5
    DeleteFailed {} -> 5
    EditFailed {} -> 5
    ReadBackUnreadable written _ -> afterWrite written
    ReadBackDiffers written _ -> afterWrite written
  where
    afterWrite = \case
        Unwritten -> 1
        Written _ -> 5
        Changed _ -> 5


-- | What happened and what is left, for a person; the fork and tag name
-- the release.
describeReleaseError :: RepoRef -> Tag -> ReleaseError -> Text
describeReleaseError fork tag = \case
    LocalZipUnreadable failure -> "cannot read the zip: " <> describeFileFailure failure
    Unreadable failure -> "cannot read the fork: " <> describeApiFailure failure <> "; nothing was written"
    GitUnreadable failure -> "git cannot compare the commits: " <> describeGitFailure failure <> "; nothing was written"
    ReleaseExists rid -> "already on " <> forkName <> ": release " <> showId rid <> " of the tag " <> tagName
    TagExists c -> "already on " <> forkName <> ": the tag " <> tagName <> " (at " <> renderSha c <> ")"
    BranchMissing b -> forkName <> " has no branch " <> b.unBranchName <> ": run the push step first"
    BranchNotAt b at want ->
        forkName <> " has " <> b.unBranchName <> " at " <> renderSha at <> ", not the inputs commit " <> renderSha want <> ": run the push step first"
    NoRelease -> forkName <> " has no release of the tag " <> tagName
    NotTheRelease want got -> "the release of " <> tagName <> " is now " <> showId got <> ", not " <> showId want
    NoTag -> forkName <> " has no tag " <> tagName
    NotAnAncestor tagC new -> "the tag " <> tagName <> " (" <> renderSha tagC <> ") is not an ancestor of the inputs commit " <> renderSha new
    PlayChanged tagC new ->
        "play's tree at " <> renderSha new <> " is not the tag's (" <> renderSha tagC <> ") outside the inputs folder"
    CreateFailed failure ->
        "creating the release failed: "
            <> describeApiFailure failure
            <> "; check "
            <> forkName
            <> "'s releases for a half-made one (nothing is retried)"
    UploadFailed rid name failure -> "uploading " <> name.unAssetName <> " failed: " <> describeApiFailure failure <> "; " <> leftCreated rid
    UpdateUploadFailed rid name failure ->
        "uploading "
            <> name.unAssetName
            <> " failed: "
            <> describeApiFailure failure
            <> "; release "
            <> showId rid
            <> " is unchanged (nothing else was sent; after a timeout, look for a new asset by hand)"
    DeleteFailed rid added old left failure ->
        "deleting the old asset "
            <> showAsset old
            <> " failed: "
            <> describeApiFailure failure
            <> "; "
            <> partly rid added ("old assets left: " <> assets left)
    EditFailed rid added failure ->
        "replacing the title and body failed: " <> describeApiFailure failure <> "; " <> partly rid added "old assets deleted"
    ReadBackUnreadable written why -> "reading the release back failed: " <> why <> after written
    ReadBackDiffers written ms ->
        "the release does not match: " <> T.intercalate "; " (map describeMismatch ms) <> after written
  where
    forkName = renderRepoRef fork
    tagName = tag.unTag
    showId rid = T.pack $ show rid.unReleaseId
    showAsset a = T.pack $ show a.unAssetId
    assets = T.unwords . map showAsset
    leftCreated rid = "release " <> showId rid <> " (" <> tagName <> ") exists on " <> forkName <> ": clean it up by hand; nothing was deleted"
    partly rid added what =
        "release " <> showId rid <> " (" <> tagName <> ") is partly updated (new asset " <> showAsset added <> ", " <> what <> "): finish it by hand"
    after = \case
        Unwritten -> ""
        Written rid -> "; " <> leftCreated rid
        Changed rid -> "; release " <> showId rid <> " (" <> tagName <> ") was updated and does not read back as planned: check it by hand"
    sized (n, s) = n.unAssetName <> " (" <> T.pack (show s) <> " bytes)"
    describeMismatch = \case
        TagIs t -> "the tag is " <> t.unTag
        TitleIs t -> "the title is " <> T.pack (show t)
        BodyDiffers -> "the body differs from the notes"
        AuthorIs l -> "it was made by " <> l.unLogin
        IsDraft -> "it is a draft"
        IsPreRelease -> "it is a pre-release"
        AssetsAre found zipEntry ->
            "the assets are "
                <> (if null found then "none" else T.intercalate ", " $ map sized found)
                <> ", not just "
                <> sized zipEntry
        DownloadIs sha -> "the downloaded asset's SHA-256 is " <> renderSha256 sha <> ", not the zip's"
        NotLatest other -> "it is not the Latest release (" <> maybe "none is" (\t -> t.unTag <> " is") other <> ")"
        TagAt c -> "the tag is at " <> renderSha c


-- | One line: what was done, and the release's page.
renderReleaseOutcome :: BaseUrl -> RepoRef -> Outcome -> Text
renderReleaseOutcome base fork = \case
    Created r -> "published " <> r.tag.unTag <> " (id " <> showId r <> "), read back and compared: " <> page r
    Updated r added old ->
        "updated "
            <> r.tag.unTag
            <> " (id "
            <> showId r
            <> "): new asset "
            <> T.pack (show added.unAssetId)
            <> ", old asset(s) "
            <> (if null old then "none" else T.unwords [T.pack $ show a.unAssetId | a <- old])
            <> " deleted, title and body replaced; read back and compared: "
            <> page r
    Verified r -> "verified " <> r.tag.unTag <> " (id " <> showId r <> "): " <> page r
  where
    showId r = T.pack $ show r.releaseId.unReleaseId
    page r = T.dropWhileEnd (== '/') (renderBaseUrl base) <> "/" <> renderRepoRef fork <> "/releases/tag/" <> r.tag.unTag
