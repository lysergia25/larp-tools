-- | A shader program's hash, as larp's logs and the shader file name it.
module LarpTools.Shader.ProgramHash
    ( ProgramHash
    , mkProgramHash
    , renderProgramHash
    ) where

import Data.Char (isDigit)
import Data.Text (Text)

import Data.Text qualified as T


-- | A program's hash: the first 16 hex digits (lower case) of the BLAKE3
-- of its container, as larp's logs name it.
newtype ProgramHash = ProgramHash Text
    deriving stock (Eq, Ord, Show)


-- | Sixteen lower-case hex digits; upper case is taken and lowered.
mkProgramHash :: Text -> Either Text ProgramHash
mkProgramHash raw
    | T.length t == 16 && T.all (\c -> isDigit c || c `elem` ['a' .. 'f']) t = Right $ ProgramHash t
    | otherwise = Left $ "not a program hash (16 hex digits): " <> raw
  where
    t = T.toLower raw


-- | The sixteen digits.
renderProgramHash :: ProgramHash -> Text
renderProgramHash (ProgramHash t) = t
