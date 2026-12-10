{-# LANGUAGE TypeFamilies #-}

{- | Work side by side: a list run through an action, at most so many at
once, the results in the list's order whatever order they finish in. An
effect, so a command that runs work side by side says so in its type; the
real interpreter uses threads, and a failure in one cancels the others
(their own cleanup runs).
-}
module LarpTools.Pool
    ( Pool (..)
    , forEachAtOnce
    , runPoolIO
    ) where

import Control.Concurrent.Async (mapConcurrently)
import Control.Concurrent.QSem (newQSem, signalQSem, waitQSem)
import Control.Exception (bracket_)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, Limit (..), Persistence (..), UnliftStrategy (..), (:>))
import Effectful.Dispatch.Dynamic (interpret, localUnliftIO, send)
import Numeric.Natural (Natural)


-- | Running work side by side.
data Pool :: Effect where
    ForEachAtOnce :: Natural -> [a] -> (a -> m b) -> Pool m [b]


type instance DispatchOf Pool = Dynamic


-- | Each item through the action, at most @n@ at once (at least one);
-- the results in the items' order.
forEachAtOnce :: (Pool :> es) => Natural -> [a] -> (a -> Eff es b) -> Eff es [b]
forEachAtOnce n items action = send $ ForEachAtOnce n items action


-- | Threads, as many as the limit lets run.
runPoolIO :: (IOE :> es) => Eff (Pool : es) a -> Eff es a
runPoolIO = interpret $ \env -> \case
    ForEachAtOnce n items action ->
        localUnliftIO env (ConcUnlift Ephemeral Unlimited) $ \unlift -> do
            slots <- newQSem $ max 1 $ fromIntegral $ min n 4096
            mapConcurrently (bracket_ (waitQSem slots) (signalQSem slots) . unlift . action) items
