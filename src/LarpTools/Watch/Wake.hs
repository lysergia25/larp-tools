{- | Which news ends @watch --wait@, as the command line names it. The
rest of a check's news is still reported, in the report that ends the
wait. At every level, a push, close, merge or reopen of our own (the fork
owner's, or the signed-in user's) never ends a wait.
-}
module LarpTools.Watch.Wake
    ( Wake (..)
    , defaultWake
    , parseWake
    , renderWake
    ) where

import Data.Text (Text)


-- | Which news ends a wait.
data Wake
    = -- | A change in our pull requests' merge readiness (GitHub's review
      -- decision or merge state status), a close, merge or reopen of one
      -- by someone else, or a new conflict; on others' threads, as
      -- 'WakeOurs'. Comments, reviews and pushes on ours wait. On a forge
      -- that cannot tell readiness (Forgejo), the same as 'WakeOurs'.
      WakeDecisions
    | -- | News the owner acts on: anything on our pull requests (others'
      -- comments, reviews and pushes, a close, merge or reopen, a new
      -- conflict), and on others' threads only a close, merge or reopen,
      -- or a head that moved past our review.
      WakeOurs
    | -- | Any news, readiness included.
      WakeAll
    deriving stock (Eq, Show, Bounded, Enum)


-- | When the command line names none: 'WakeDecisions'.
defaultWake :: Wake
defaultWake = WakeDecisions


-- | @decisions@, @ours@ or @all@.
parseWake :: Text -> Either Text Wake
parseWake = \case
    "decisions" -> Right WakeDecisions
    "ours" -> Right WakeOurs
    "all" -> Right WakeAll
    other -> Left $ "decisions, ours or all, not " <> other


-- | @decisions@, @ours@ or @all@, as the command line spells them.
renderWake :: Wake -> Text
renderWake = \case
    WakeDecisions -> "decisions"
    WakeOurs -> "ours"
    WakeAll -> "all"
