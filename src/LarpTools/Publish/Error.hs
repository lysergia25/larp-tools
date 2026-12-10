-- | Why a @publish@ step stopped, how to say it, and its exit code.
module LarpTools.Publish.Error
    ( PublishError (..)
    , ReleaseCommand (..)
    , describePublishError
    , publishExitCode
    ) where

import Data.Text (Text)

import LarpTools.Forge.Types (Tag)
import LarpTools.Forge.WriteFailure (WriteFailure (..), describeWriteFailure)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.Types (PublishSettings (..))
import LarpTools.Release.Publish (ReleaseError, describeReleaseError, releaseExitCode)


-- | Why a step stopped.
data PublishError
    = -- | A check said no; nothing public was written.
      Refused Text
    | -- | A read, a tool or a local write failed; nothing public was
      -- written.
      Broken Text
    | -- | The push happened and the branch is not as planned.
      PushedWrong Text
    | -- | The release command failed (its own error says what is left).
      ReleaseFailed ReleaseCommand Tag ReleaseError
    | -- | After an update, the tag moved.
      TagMoved Text
    | -- | A test build's upload failed (its failure says whether it may
      -- have happened).
      UploadFailed WriteFailure
    | -- | A test build was uploaded and does not read back as planned.
      UploadedWrong Text
    deriving stock (Eq, Show)


-- | Which @release@ command the release step ran.
data ReleaseCommand
    = CreateRelease
    | UpdateRelease
    deriving stock (Eq, Show)


-- | As the command line spells it.
releaseCommandWord :: ReleaseCommand -> Text
releaseCommandWord = \case
    CreateRelease -> "create"
    UpdateRelease -> "update"


-- | One message for a person.
describePublishError :: PublishSettings -> PublishError -> Text
describePublishError settings = \case
    Refused why -> why
    Broken why -> why
    PushedWrong why -> why
    ReleaseFailed command tag failure -> "release " <> releaseCommandWord command <> ": " <> describeReleaseError settings.site.fork tag failure
    TagMoved why -> why
    UploadFailed failure -> "upload: " <> describeWriteFailure failure
    UploadedWrong why -> why


-- | 1 refused or failed with nothing public written; 5 something public
-- was written and is not as planned (fix it by hand). (2, usage and
-- config, is Main's.)
publishExitCode :: PublishError -> Int
publishExitCode = \case
    Refused _ -> 1
    Broken _ -> 1
    PushedWrong _ -> 5
    ReleaseFailed _ _ failure -> if releaseExitCode failure == 5 then 5 else 1
    TagMoved _ -> 5
    UploadFailed failure -> case failure of
        MaybeWritten _ -> 5
        _ -> 1
    UploadedWrong _ -> 5
