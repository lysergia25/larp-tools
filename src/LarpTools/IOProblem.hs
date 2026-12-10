{- | Why a file or folder could not be used, read from the system's IO
error into a closed type, with one message that says what to do. The
library's own wording (the call that failed, its errno text) goes no
further than 'OtherIO'.
-}
module LarpTools.IOProblem
    ( IOProblem (..)
    , ioProblem
    , describeIOProblem
    ) where

import Data.Text (Text)
import GHC.IO.Exception (IOErrorType (..), IOException (..))

import Data.Text qualified as T


-- | What went wrong with a path.
data IOProblem
    = -- | Nothing is there.
      Missing
    | -- | The account may not read or write it.
      NoPermission
    | -- | A folder where a file was wanted, or the other way round.
      WrongKind
    | -- | Something is already there.
      AlreadyThere
    | -- | The disk (or a quota) is full.
      DiskFull
    | -- | Anything else: the system's short description.
      OtherIO Text
    deriving stock (Eq, Show)


-- | The problem an IO error stands for.
ioProblem :: IOException -> IOProblem
ioProblem e = case e.ioe_type of
    NoSuchThing -> Missing
    PermissionDenied -> NoPermission
    InappropriateType -> WrongKind
    AlreadyExists -> AlreadyThere
    ResourceExhausted -> DiskFull
    other -> OtherIO $ T.pack $ if null e.ioe_description then show other else e.ioe_description


-- | Why, and the next step; the caller names the path.
describeIOProblem :: IOProblem -> Text
describeIOProblem = \case
    Missing -> "it does not exist; check the path"
    NoPermission -> "permission denied; check its permissions"
    WrongKind -> "it is a folder where a file was wanted, or a file where a folder was"
    AlreadyThere -> "something is already there; move it away first"
    DiskFull -> "the disk is full; free some space and run again"
    OtherIO why -> why
