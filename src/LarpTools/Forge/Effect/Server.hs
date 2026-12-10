{-# LANGUAGE TypeFamilies #-}

-- | What the host says about itself and about the token's user.
module LarpTools.Forge.Effect.Server
    ( Server (..)
    , getServerVersion
    , getCurrentUser
    , runServerHttp
    ) where

import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)

import LarpTools.Forge.Error (ApiFailure)
import LarpTools.Forge.Http (Client, getOne)
import LarpTools.Forge.Types (Login, ServerVersion, apiPath)
import LarpTools.Forge.Wire (decodeLogin, decodeServerVersion)
import LarpTools.Log (Log)


-- | The host-level operations.
data Server :: Effect where
    GetServerVersion :: Server m (Either ApiFailure ServerVersion)
    GetCurrentUser :: Server m (Either ApiFailure Login)


type instance DispatchOf Server = Dynamic


-- | @/version@; answers without a token.
getServerVersion :: (Server :> es) => Eff es (Either ApiFailure ServerVersion)
getServerVersion = send GetServerVersion


-- | The login the token belongs to (@/user@).
getCurrentUser :: (Server :> es) => Eff es (Either ApiFailure Login)
getCurrentUser = send GetCurrentUser


-- | Answer from the forge.
runServerHttp :: (IOE :> es, Log :> es) => Client -> Eff (Server : es) a -> Eff es a
runServerHttp client = interpret_ $ \case
    GetServerVersion -> getOne client (apiPath ["version"]) [] decodeServerVersion
    GetCurrentUser -> getOne client (apiPath ["user"]) [] decodeLogin
