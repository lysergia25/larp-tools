{- | Where test builds live, by the host's forge. On Forgejo a test build
is a version of the fork owner's generic package @larp-test@. GitHub has
no generic packages ("Introduction to GitHub Packages": npm, RubyGems,
Maven, Gradle, NuGet and containers), so there it is a pre-release of
the fork, tagged @test-<version>@ on the build's branch, with the zip as
its one asset (up to 1000 assets a release, each under 2 GiB, no total
or bandwidth limit: "About releases"); removing it removes the release,
its tag, and its branch when that is a @test/@ branch still at the
build's commit.

'publishTest' and 'deleteTest' gather, decide with a pure plan
('planDeletion'), then write; the commands ('LarpTools.Publish' and
@package list|rm@) use this module and never ask which forge it is.
-}
module LarpTools.TestStore
    ( -- * The store
      TestStore (..)
    , StoredTest (..)
    , Place (..)
    , testTag
    , parseTestTag
    , buildName

      -- * Reading
    , listTests
    , findTest
    , Limits (..)
    , readLimits
    , limitLines

      -- * Publishing
    , TestUpload (..)
    , Published (..)
    , PublishFailure (..)
    , publishTest

      -- * Deleting
    , Deletion (..)
    , planDeletion
    , deletionPlan
    , describeDeletion
    , deleteTest
    ) where

import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), runExceptT, throwE)
import Data.Text (Text)
import Data.Time (UTCTime)
import Effectful (Eff, (:>))

import Data.Text qualified as T

import LarpTools.Forge.Effect.PackageWrites (PackageWrites, deletePackageVersion, putPackageFile)
import LarpTools.Forge.Effect.Packages (Packages, getPackageVersion, getQuota, listPackageVersions)
import LarpTools.Forge.Effect.RefWrites (RefWrites, deleteBranch, deleteTag)
import LarpTools.Forge.Effect.Refs (Refs, getBranchCommit, getTagCommit)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites, createRelease, deleteRelease, uploadAsset)
import LarpTools.Forge.Effect.Releases (Releases, getReleaseByTag, listReleases)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Package (PackageEntry (..), PackageName (..), PackageVersion (..), Quota, packageFileUrl, quotaLines)
import LarpTools.Forge.Release (Asset (..), AssetName (..), Channel (..), NewRelease (..), Release (..), ReleaseId (..))
import LarpTools.Forge.Types (BaseUrl, BranchName (..), RepoRef (..), Sha, Tag (..))
import LarpTools.Publish.Tester (parseTestVersion, testPackage)


-- | The host's forge, its web root and the fork test builds go to.
data TestStore = TestStore
    { forge :: ForgeKind
    , baseUrl :: BaseUrl
    , fork :: RepoRef
    }
    deriving stock (Eq, Show)


-- | A test build the host holds.
data StoredTest = StoredTest
    { version :: PackageVersion
    , created :: Maybe UTCTime
    -- ^ When the registry made it (a release says no time here).
    , place :: Place
    }
    deriving stock (Eq, Show)


-- | Where a test build is.
data Place
    = -- | A version of the fork owner's @larp-test@ (Forgejo).
      InRegistry
    | -- | A pre-release of the fork (GitHub).
      AsPreRelease Release
    deriving stock (Eq, Show)


-- | A test build's tag on GitHub: @test-<version>@.
testTag :: PackageVersion -> Tag
testTag v = Tag $ "test-" <> v.unPackageVersion


-- | A test build as messages name it: @larp-test V@ (a registry's
-- version) or @the pre-release test-V@.
buildName :: ForgeKind -> PackageVersion -> Text
buildName kind v = case kind of
    Forgejo -> testPackage.unPackageName <> " " <> v.unPackageVersion
    GitHub -> "the pre-release " <> unTag (testTag v)


-- | The version a tag is a test build's, if it is one.
parseTestTag :: Tag -> Maybe PackageVersion
parseTestTag tag = do
    raw <- T.stripPrefix "test-" tag.unTag
    let v = PackageVersion raw
    _ <- parseTestVersion v
    pure v


-- | Every test build, newest first: the registry's versions, or the
-- fork's pre-releases whose tag is a test build's.
listTests :: (Packages :> es, Releases :> es) => TestStore -> Eff es (Either ApiFailure [StoredTest])
listTests store = case store.forge of
    Forgejo -> fmap (map registered) <$> listPackageVersions store.fork.owner testPackage
    GitHub ->
        fmap (\rs -> [StoredTest {version = v, created = Nothing, place = AsPreRelease r} | r <- rs, r.channel == PreRelease, Just v <- [parseTestTag r.tag]])
            <$> listReleases store.fork
  where
    registered e = StoredTest {version = e.version, created = Just e.created, place = InRegistry}


-- | One test build by version; 'Nothing' when there is none. On GitHub
-- any release of the test tag counts, so none is ever made twice.
findTest :: (Packages :> es, Releases :> es) => TestStore -> PackageVersion -> Eff es (Either ApiFailure (Maybe StoredTest))
findTest store v = case store.forge of
    Forgejo ->
        absentAsNothing (\e -> StoredTest {version = e.version, created = Just e.created, place = InRegistry})
            <$> getPackageVersion store.fork.owner testPackage v
    GitHub -> absentAsNothing (\r -> StoredTest {version = v, created = Nothing, place = AsPreRelease r}) <$> getReleaseByTag store.fork (testTag v)
  where
    absentAsNothing f = \case
        Right a -> Right $ Just $ f a
        Left (NotFound _) -> Right Nothing
        Left failure -> Left failure


-- | What limits the store's space.
data Limits
    = -- | Forgejo's quota, 'Nothing' when the host keeps none.
      RegistryQuota (Maybe Quota)
    | -- | GitHub's rules for release assets, which need no request.
      ReleaseAssetRules
    deriving stock (Eq, Show)


-- | The store's limits: Forgejo's quota (a 404 is none), GitHub's rules.
readLimits :: (Packages :> es) => TestStore -> Eff es (Either ApiFailure Limits)
readLimits store = case store.forge of
    Forgejo ->
        getQuota >>= \case
            Right q -> pure $ Right $ RegistryQuota $ Just q
            Left (NotFound _) -> pure $ Right $ RegistryQuota Nothing
            Left failure -> pure $ Left failure
    GitHub -> pure $ Right ReleaseAssetRules


-- | The limits for a person.
limitLines :: Limits -> [Text]
limitLines = \case
    RegistryQuota q -> quotaLines q
    ReleaseAssetRules ->
        ["quota: GitHub keeps none for release assets: up to 1000 per release, each under 2 GiB, no total or bandwidth limit"]


-- | A test build to publish.
data TestUpload = TestUpload
    { version :: PackageVersion
    , zipName :: Text
    , zipPath :: FilePath
    , branch :: BranchName
    -- ^ The branch built; on GitHub the tag is made at its tip.
    , title :: Text
    -- ^ The pre-release's title (GitHub).
    , notes :: Text
    -- ^ The pre-release's notes (GitHub).
    }
    deriving stock (Eq, Show)


-- | Where a published test build is.
data Published = Published
    { download :: Text
    -- ^ The zip's public URL.
    , page :: Maybe Text
    -- ^ The pre-release's tag (GitHub).
    }
    deriving stock (Eq, Show)


-- | Why publishing stopped.
data PublishFailure
    = -- | Nothing was made (or the forge's answer leaves it open).
      NotPublished ApiFailure
    | -- | The pre-release was made but its zip was not attached.
      ReleaseWithoutZip ReleaseId Tag ApiFailure
    deriving stock (Eq, Show)


-- | Publish a test build: put the zip in the registry, or make the
-- pre-release at the branch and attach the zip. Nothing is retried.
publishTest :: (PackageWrites :> es, ReleaseWrites :> es) => TestStore -> TestUpload -> Eff es (Either PublishFailure Published)
publishTest store up = case store.forge of
    Forgejo ->
        putPackageFile store.fork.owner testPackage up.version up.zipName up.zipPath <&&> \() ->
            Published {download = packageFileUrl store.baseUrl store.fork.owner testPackage up.version up.zipName, page = Nothing}
    GitHub -> runExceptT $ do
        let tag = testTag up.version
        release <-
            ExceptT $
                either (Left . NotPublished) Right
                    <$> createRelease store.fork NewRelease {tag, target = up.branch, title = up.title, body = up.notes, channel = PreRelease}
        asset <- ExceptT $ either (Left . ReleaseWithoutZip release.releaseId tag) Right <$> uploadAsset store.fork release.releaseId (AssetName up.zipName) up.zipPath
        pure Published {download = asset.download, page = Just tag.unTag}
  where
    action <&&> f = either (Left . NotPublished) (Right . f) <$> action


-- | What removing a test build deletes, and what it keeps and why.
data Deletion
    = -- | The registry's version.
      DeleteVersion PackageVersion
    | -- | The pre-release, its tag if it is still there, and its branch,
      -- or why the branch stays.
      DeletePreRelease ReleaseId (Maybe Tag) (Either Text BranchName)
    deriving stock (Eq, Show)


-- | What removing a stored test build deletes, from what the fork has:
-- the tag's commit and the release's branch's tip ('Nothing' when there
-- is none). The branch goes only when it is a @test/@ branch at the
-- tag's commit: a branch that moved on, or one that is not a test
-- build's own (play, a pull request's), stays.
planDeletion :: StoredTest -> Maybe Sha -> Maybe Sha -> Deletion
planDeletion stored tagCommit branchTip = case stored.place of
    InRegistry -> DeleteVersion stored.version
    AsPreRelease r ->
        DeletePreRelease r.releaseId (r.tag <$ tagCommit) $
            let branch = BranchName r.target
             in case (tagCommit, branchTip) of
                    _ | not ("test/" `T.isPrefixOf` r.target) -> Left $ "the branch " <> r.target <> " stays: not a test/ branch"
                    (_, Nothing) -> Left $ "the branch " <> r.target <> " is gone already"
                    (Just c, Just tip) | c == tip -> Right branch
                    (Nothing, Just _) -> Left $ "the branch " <> r.target <> " stays: the tag is gone, so its commit is unknown"
                    _ -> Left $ "the branch " <> r.target <> " stays: it moved past the build's commit"


-- | What removing a test build would delete: what the fork has, read,
-- then 'planDeletion'.
deletionPlan :: (Refs :> es) => TestStore -> StoredTest -> Eff es (Either ApiFailure Deletion)
deletionPlan store stored = runExceptT $ case stored.place of
    InRegistry -> pure $ planDeletion stored Nothing Nothing
    AsPreRelease r -> do
        tagCommit <- optional $ getTagCommit store.fork r.tag
        tip <- optional $ getBranchCommit store.fork (BranchName r.target)
        pure $ planDeletion stored tagCommit tip
  where
    optional call =
        lift call >>= \case
            Right a -> pure $ Just a
            Left (NotFound _) -> pure Nothing
            Left failure -> throwE failure


-- | What a plan deletes besides the build itself ('buildName'), and
-- what it keeps and why, for a person.
describeDeletion :: Deletion -> [Text]
describeDeletion = \case
    DeleteVersion _ -> []
    DeletePreRelease _ tag branch ->
        ["the tag " <> t.unTag | Just t <- [tag]]
            <> either pure (\b -> ["the branch " <> b.unBranchName]) branch


-- | Remove a test build: plan ('deletionPlan'), then delete in order
-- (release, tag, branch). Answers what was deleted and kept, one line
-- each; the first failed delete stops it.
deleteTest
    :: (PackageWrites :> es, ReleaseWrites :> es, RefWrites :> es, Refs :> es)
    => TestStore
    -> StoredTest
    -> Eff es (Either ApiFailure [Text])
deleteTest store stored = runExceptT $ do
    plan <- ExceptT $ deletionPlan store stored
    case plan of
        DeleteVersion v -> do
            ExceptT $ deletePackageVersion store.fork.owner testPackage v
            pure ["deleted " <> buildName Forgejo v]
        DeletePreRelease rid tag branch -> do
            ExceptT $ deleteRelease store.fork rid
            tagLine <- case tag of
                Just t -> do
                    ExceptT $ deleteTag store.fork t
                    pure ["deleted the tag " <> t.unTag]
                Nothing -> pure []
            branchLine <- case branch of
                Right b -> do
                    ExceptT $ deleteBranch store.fork b
                    pure ["deleted the branch " <> b.unBranchName]
                Left why -> pure [why]
            pure $ ("deleted " <> buildName GitHub stored.version) : tagLine <> branchLine
