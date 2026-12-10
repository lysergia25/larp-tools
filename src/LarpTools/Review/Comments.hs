{- | The inline comments file @review post@ takes: a JSON array of objects
with @path@, @line@ (at least 1), @side@ (@RIGHT@ for the new file,
@LEFT@ for the old), a non-empty @body@, and for a range a @start_line@
below @line@ with an optional @start_side@. These are the names the old
@review-comments.py@ read, so existing files keep working. Forgejo puts a
comment on one side only, so a @start_side@ other than @side@ is refused.
-}
module LarpTools.Review.Comments
    ( DraftComment (..)
    , parseComments
    , commentLabel
    , sideName
    ) where

import Control.Monad (unless, when)
import Data.Aeson (Object, Value (..))
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Scientific (floatingOrInteger)
import Data.Text (Text)
import Numeric.Natural (Natural)

import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import LarpTools.Review.Diff (CommentTarget (..), Side (..))


-- | One comment from the file, numbered from 1 in file order.
data DraftComment = DraftComment
    { index :: Int
    , target :: CommentTarget
    , body :: Text
    }
    deriving stock (Eq, Show)


-- | Read a comments file; the message names the comment and what is wrong.
parseComments :: LBS.ByteString -> Either Text (NonEmpty DraftComment)
parseComments raw = do
    value <- either (Left . ("not JSON: " <>) . T.pack) Right $ Aeson.eitherDecode raw
    items <- case value of
        Array a -> maybe (Left "the file is an empty array") Right $ NE.nonEmpty $ toList a
        _ -> Left "the file is not a JSON array"
    traverse (uncurry draft) $ NE.zip (1 NE.:| [2 ..]) items


draft :: Int -> Value -> Either Text DraftComment
draft n = \case
    Object o -> do
        let extra = filter (`notElem` known) $ map Key.toText $ KeyMap.keys o
        unless (null extra) $ bad $ "has unknown keys " <> T.intercalate ", " extra
        path <- case KeyMap.lookup "path" o of
            Just (String p) | not (T.null p) -> Right p
            _ -> bad "needs a path"
        line <- maybe (bad "needs a line >= 1 and side RIGHT or LEFT") Right $ lineAt o "line"
        side <- maybe (bad "needs a line >= 1 and side RIGHT or LEFT") Right $ sideAt o "side"
        body <- case KeyMap.lookup "body" o of
            Just (String b) | not (T.null $ T.strip b) -> Right b
            _ -> bad "needs a non-empty body"
        start <- case KeyMap.lookup "start_line" o of
            Nothing -> Right Nothing
            Just Null -> Right Nothing
            Just _ -> do
                first <- maybe badRange Right $ lineAt o "start_line"
                startSide <-
                    if KeyMap.member "start_side" o
                        then maybe badRange Right $ sideAt o "start_side"
                        else Right side
                when (first >= line) badRange
                when (startSide /= side) $
                    bad "start_side must equal side: Forgejo comments on one side only"
                Right $ Just first
        Right DraftComment {index = n, target = CommentTarget {path, side, line, start}, body}
    _ -> bad "is not an object"
  where
    bad :: Text -> Either Text a
    bad why = Left $ "comment " <> T.pack (show n) <> " " <> why
    badRange :: Either Text a
    badRange = bad "start_line must be below line, start_side RIGHT or LEFT"
    known = ["path", "line", "side", "body", "start_line", "start_side"]


-- | A whole number of at least 1 under the key; a boolean or a string is
-- not one.
lineAt :: Object -> Aeson.Key -> Maybe Natural
lineAt o key = case KeyMap.lookup key o of
    Just (Number x) | Right i <- floatingOrInteger x :: Either Double Integer, i >= 1 -> Just $ fromInteger i
    _ -> Nothing


-- | @RIGHT@ or @LEFT@ under the key.
sideAt :: Object -> Aeson.Key -> Maybe Side
sideAt o key = case KeyMap.lookup key o of
    Just (String "RIGHT") -> Just NewSide
    Just (String "LEFT") -> Just OldSide
    _ -> Nothing


-- | @comment N (path:line SIDE)@, with @, from line S@ for a range: how
-- messages name a comment.
commentLabel :: DraftComment -> Text
commentLabel c =
    "comment "
        <> tshow c.index
        <> " ("
        <> c.target.path
        <> ":"
        <> tshow c.target.line
        <> " "
        <> sideName c.target.side
        <> maybe "" (\s -> ", from line " <> tshow s) c.target.start
        <> ")"
  where
    tshow :: (Show a) => a -> Text
    tshow = T.pack . show


-- | The file's name for a side.
sideName :: Side -> Text
sideName = \case
    NewSide -> "RIGHT"
    OldSide -> "LEFT"
