{- | Which forge software a host runs. It decides the API's address, how
the token is sent, how listings page, and the shapes of the replies;
each effect has an interpreter per kind.
-}
module LarpTools.Forge.Kind
    ( ForgeKind (..)
    , parseForgeKind
    , renderForgeKind
    ) where

import Data.Text (Text)


-- | The forges the tool speaks to.
data ForgeKind
    = -- | Forgejo (and Gitea): the API under @/api/v1@, @token@ auth,
      -- @x-total-count@ on listings.
      Forgejo
    | -- | GitHub: the API on its own host, @Bearer@ auth, @Link@ headers
      -- only.
      GitHub
    deriving stock (Eq, Show, Bounded, Enum)


-- | The config's spelling: @forgejo@ or @github@.
parseForgeKind :: Text -> Either Text ForgeKind
parseForgeKind = \case
    "forgejo" -> Right Forgejo
    "github" -> Right GitHub
    other -> Left $ "kind: \"forgejo\" or \"github\", not " <> other


-- | The config's spelling.
renderForgeKind :: ForgeKind -> Text
renderForgeKind = \case
    Forgejo -> "forgejo"
    GitHub -> "github"
