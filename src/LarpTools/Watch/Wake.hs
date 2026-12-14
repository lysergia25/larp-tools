{- | Which news ends @watch --wait@, as the command line names it. The
rest of a check's news is still reported, in the report that ends the
wait.
-}
module LarpTools.Watch.Wake
    ( Wake (..)
    , parseWake
    , renderWake
    ) where

import Data.Text (Text)


-- | Which news ends a wait.
data Wake
    = -- | News the owner acts on: anything on our pull requests (others'
      -- comments, reviews and pushes, a close, merge or reopen, a new
      -- conflict), and on others' threads only a close, merge or reopen,
      -- or a head that moved past our review.
      WakeOurs
    | -- | Any news.
      WakeAll
    deriving stock (Eq, Show, Bounded, Enum)


-- | @ours@ or @all@.
parseWake :: Text -> Either Text Wake
parseWake = \case
    "ours" -> Right WakeOurs
    "all" -> Right WakeAll
    other -> Left $ "ours or all, not " <> other


-- | @ours@ or @all@, as the command line spells them.
renderWake :: Wake -> Text
renderWake = \case
    WakeOurs -> "ours"
    WakeAll -> "all"
