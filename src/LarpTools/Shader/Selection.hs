-- | Which programs @shader info@ is asked about.
module LarpTools.Shader.Selection
    ( Selection (..)
    ) where

import Data.List.NonEmpty (NonEmpty)

import LarpTools.Shader.ProgramHash (ProgramHash)


-- | Which programs.
data Selection
    = AllPrograms
    | Programs (NonEmpty ProgramHash)
    deriving stock (Eq, Show)
