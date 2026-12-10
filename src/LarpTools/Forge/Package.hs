{- | The forge's package registry as the tool uses it: generic packages of
an owner, their versions, where a version's file is downloaded, and the
account's quota.
-}
module LarpTools.Forge.Package
    ( PackageName (..)
    , PackageVersion (..)
    , PackageEntry (..)
    , Quota (..)
    , QuotaLimit (..)
    , packageFilePath
    , packageFileUrl
    , quotaLines
    ) where

import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

import Data.Text qualified as T

import LarpTools.Forge.Types (ApiPath, BaseUrl, Owner (..), packagesPath, renderApiPath, renderBaseUrl)


-- | A generic package's name, such as @larp-test@.
newtype PackageName = PackageName {unPackageName :: Text}
    deriving stock (Eq, Ord, Show)


-- | One of its versions, as the forge spells it.
newtype PackageVersion = PackageVersion {unPackageVersion :: Text}
    deriving stock (Eq, Ord, Show)


-- | A version as the forge lists it.
data PackageEntry = PackageEntry
    { name :: PackageName
    , version :: PackageVersion
    , created :: UTCTime
    }
    deriving stock (Eq, Show)


-- | The account's quota: what its packages take, and each rule that
-- limits them.
data Quota = Quota
    { packagesUsed :: Natural
    -- ^ Bytes.
    , limits :: [QuotaLimit]
    }
    deriving stock (Eq, Show)


-- | One rule of the account's quota groups.
data QuotaLimit = QuotaLimit
    { limit :: Integer
    -- ^ Bytes; negative is no limit (Forgejo's -1).
    , subjects :: [Text]
    -- ^ What it counts, such as @size:assets:packages:all@ or @size:all@.
    }
    deriving stock (Eq, Show)


-- | A version's file in the registry: the upload's path and the download's.
packageFilePath :: Owner -> PackageName -> PackageVersion -> Text -> ApiPath
packageFilePath owner name version file =
    packagesPath [owner.unOwner, "generic", name.unPackageName, version.unPackageVersion, file]


-- | The URL anyone downloads a version's file from, without a token.
packageFileUrl :: BaseUrl -> Owner -> PackageName -> PackageVersion -> Text -> Text
packageFileUrl base owner name version file =
    T.dropWhileEnd (== '/') (renderBaseUrl base) <> renderApiPath (packageFilePath owner name version file)


-- | The quota for a person: 'Nothing' when the host has none (its quota
-- endpoint answers 404), else what packages use and each rule that
-- counts them.
quotaLines :: Maybe Quota -> [Text]
quotaLines = \case
    Nothing -> ["quota: the host keeps no quota (GET /user/quota answers 404); packages use what the disk allows"]
    Just q ->
        ("quota: packages use " <> bytes q.packagesUsed)
            : case [l | l <- q.limits, any countsPackages l.subjects] of
                [] -> ["quota: no rule limits packages"]
                rules -> ["quota: " <> describe l | l <- rules]
  where
    countsPackages s = s `elem` ["size:all", "size:assets:all", "size:assets:packages:all"]
    describe l
        | l.limit < 0 = "no limit (" <> T.intercalate ", " l.subjects <> ")"
        | otherwise = "limit " <> bytes (fromInteger l.limit) <> " (" <> T.intercalate ", " l.subjects <> ")"


-- | Bytes, and MiB for a person.
bytes :: Natural -> Text
bytes n = tshow n <> " bytes (" <> tshow (n `div` (1024 * 1024)) <> " MiB)"
  where
    tshow :: (Show a) => a -> Text
    tshow = T.pack . show
