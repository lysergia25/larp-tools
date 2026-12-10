-- | The steps of @larp-tools publish@, as the command line names them.
module LarpTools.Publish.Step
    ( Step (..)
    , parseStep
    ) where

import Data.Text (Text)


-- | Which step to run; 'AllSteps' runs every one in order and stops at
-- the first that fails.
data Step
    = CheckStep
    | InputsStep
    | PackageStep
    | NotesStep
    | PushStep
    | ReleaseStep
    | -- | A test build's upload ("LarpTools.Publish.Tester"), in place of
      -- notes, push and release.
      UploadStep
    | AllSteps
    deriving stock (Eq, Show, Bounded, Enum)


-- | A step by its word: @check@, @inputs@, @package@, @notes@, @push@,
-- @release@, @upload@ or @all@.
parseStep :: Text -> Either Text Step
parseStep = \case
    "check" -> Right CheckStep
    "inputs" -> Right InputsStep
    "package" -> Right PackageStep
    "notes" -> Right NotesStep
    "push" -> Right PushStep
    "release" -> Right ReleaseStep
    "upload" -> Right UploadStep
    "all" -> Right AllSteps
    other -> Left $ "check, inputs, package, notes, push, release, upload or all, not " <> other
