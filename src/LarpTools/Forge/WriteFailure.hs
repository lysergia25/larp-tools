{- | What a failed write says about the forge afterwards: refused for this
account, refused for its input, or maybe done. Writes are never retried
("LarpTools.Forge.Http"), so a write that may have happened is left for a
person to check.
-}
module LarpTools.Forge.WriteFailure
    ( WriteFailure (..)
    , classifyWrite
    , writeExitCode
    , describeWriteFailure
    ) where

import Data.Text (Text)

import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Types (renderApiPath)


-- | A failed write, by what it left behind.
data WriteFailure
    = -- | 403: the account may not do this; nothing was written.
      NotPermitted ApiFailure
    | -- | The forge refused the request or never saw it (401, 404, 409,
      -- 422, a challenge); nothing was written.
      NotWritten ApiFailure
    | -- | No clear answer (a server error, no reply, an unreadable reply):
      -- the write may have happened.
      MaybeWritten ApiFailure
    deriving stock (Eq, Show)


-- | Sort a write's failure.
classifyWrite :: ApiFailure -> WriteFailure
classifyWrite failure = case failure of
    Forbidden _ _ -> NotPermitted failure
    ChallengeBlocked _ -> NotWritten failure
    Unauthorized _ -> NotWritten failure
    NotFound _ -> NotWritten failure
    Rejected {} -> NotWritten failure
    ServerError _ _ -> MaybeWritten failure
    UnexpectedStatus _ _ -> MaybeWritten failure
    Undecodable _ _ -> MaybeWritten failure
    PagingBroken _ _ -> MaybeWritten failure
    Network _ _ -> MaybeWritten failure
    RateLimited _ _ -> NotWritten failure
    GraphQLErrors _ _ -> NotWritten failure
    Unsupported _ _ -> NotWritten failure


-- | 3 when nothing was written, 5 when the write may have happened.
writeExitCode :: WriteFailure -> Int
writeExitCode = \case
    NotPermitted _ -> 3
    NotWritten _ -> 3
    MaybeWritten _ -> 5


-- | One line for a person.
describeWriteFailure :: WriteFailure -> Text
describeWriteFailure = \case
    NotPermitted failure -> case failure of
        Forbidden path msg ->
            renderApiPath path <> ": not permitted for this account (the forge said: " <> msg <> "); nothing was written"
        other -> describeApiFailure other <> "; not permitted for this account; nothing was written"
    NotWritten failure -> describeApiFailure failure <> "; nothing was written"
    MaybeWritten failure ->
        "ERROR: " <> describeApiFailure failure <> "; the write may have happened: check the forge by hand"
