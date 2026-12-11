{- | What the forges' decoders share: the small field readers both wire
formats use. Only "LarpTools.Forge.Wire" and its modules import it.
-}
module LarpTools.Forge.Wire.Internal
    ( decodeLogin
    , decodeRepoRef
    , decodeTime
    , natural
    , decodeSha
    , nullableList
    ) where

import Control.Monad (when)
import Data.Aeson (Object, Value (..), withObject, (.:), (.:?))
import Data.Aeson.Types (Parser)
import Data.Foldable (toList)
import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)

import Data.Aeson.Types qualified as Aeson
import Data.Text qualified as T

import LarpTools.Forge.Types (Login (..), Owner (..), RepoName (..), RepoRef (..), Sha, mkSha)


-- | A user object's login (@GET /user@, authors, reviewers).
decodeLogin :: Value -> Parser Login
decodeLogin = withObject "User" $ \o -> do
    login <- o .: "login"
    when (T.null login) $ fail "login: empty"
    pure $ Login login


-- | A repository object's owner and name.
decodeRepoRef :: Value -> Parser RepoRef
decodeRepoRef = withObject "Repository" $ \o -> do
    owner <- o .: "owner" >>= decodeLogin
    name <- o .: "name"
    pure RepoRef {owner = Owner owner.unLogin, name = RepoName name}


-- | A time in the forge's RFC 3339 form.
decodeTime :: Text -> Parser UTCTime
decodeTime = Aeson.parseJSON . String


-- | A count or line number, refusing a negative value by field name.
natural :: Aeson.Key -> Integer -> Parser Natural
natural key n
    | n < 0 = fail $ show key <> ": negative value " <> show n
    | otherwise = pure $ fromInteger n


-- | A full commit id.
decodeSha :: Text -> Parser Sha
decodeSha = either (fail . T.unpack) pure . mkSha


-- | A list field the forge may send as @null@ (Go's nil slice) or leave
-- out: both mean empty.
nullableList :: Object -> Aeson.Key -> (Value -> Parser a) -> Parser [a]
nullableList o key decode =
    o .:? key >>= \case
        Nothing -> pure []
        Just (Array items) -> traverse decode $ toList items
        Just other -> Aeson.typeMismatch "array or null" other
