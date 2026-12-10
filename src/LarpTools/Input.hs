{- | The files the command line names (a body, a comments file, a
watchlist, a plan), read before a command runs, with one error type for
all of them: which file (by what it is and its flag or argument), and
why it cannot be used.
-}
module LarpTools.Input
    ( InputFile (..)
    , InputError (..)
    , describeInputError
    , readInputBytes
    , readInputText
    , readInputBody
    ) where

import Control.Exception (IOException, try)
import Data.ByteString (ByteString)
import Data.Text (Text)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Body (usableBody)
import LarpTools.IOProblem (IOProblem, describeIOProblem, ioProblem)


-- | A file the command line names: what it is (@the body file@), the
-- flag or argument that named it (@--body@, @BODY@), and its path.
data InputFile = InputFile
    { what :: Text
    , flag :: Text
    , path :: FilePath
    }
    deriving stock (Eq, Show)


-- | Why a named file cannot be used.
data InputError
    = InputUnreadable InputFile IOProblem
    | InputNotUtf8 InputFile
    | -- | Nothing but white space, where text is to be posted.
      InputEmpty InputFile
    | -- | Its content is not what the command takes: the parser's reason.
      InputInvalid InputFile Text
    deriving stock (Eq, Show)


-- | One line: which file, where it came from, why, and the next step.
describeInputError :: InputError -> Text
describeInputError = \case
    InputUnreadable file problem -> "cannot read " <> named file <> ": " <> describeIOProblem problem
    InputNotUtf8 file -> named file <> " is not UTF-8 text; save it as UTF-8"
    InputEmpty file -> named file <> " is empty; write the text first"
    InputInvalid file why -> named file <> " is not valid: " <> why
  where
    named file = file.what <> " " <> T.pack file.path <> " (" <> file.flag <> ")"


-- | The file's bytes.
readInputBytes :: InputFile -> IO (Either InputError ByteString)
readInputBytes file =
    try (BS.readFile file.path) >>= \case
        Left (e :: IOException) -> pure $ Left $ InputUnreadable file $ ioProblem e
        Right bytes -> pure $ Right bytes


-- | The file's text, which must be UTF-8.
readInputText :: InputFile -> IO (Either InputError Text)
readInputText file = (>>= decode) <$> readInputBytes file
  where
    decode = either (const $ Left $ InputNotUtf8 file) Right . TE.decodeUtf8'


-- | Text to post: UTF-8, and not empty.
readInputBody :: InputFile -> IO (Either InputError Text)
readInputBody file = (>>= maybe (Left $ InputEmpty file) Right . usableBody) <$> readInputText file
