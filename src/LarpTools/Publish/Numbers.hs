{- | Upstream's pull request and issue numbers as imported text and local
refs give them (GitHub's: @upstream-pr/N@ refs, @<owner>/harden-<N>@
branches, the switches file, @#N@ in titles and commit subjects), and as
a host numbers them. gtahub renumbered its imports from GitHub's #4065
on by one; exzotik kept GitHub's numbers. A host's 'NumberShift' (config
@number-shift@) says which; 'toForge' is the one place numbers move.
-}
module LarpTools.Publish.Numbers
    ( ImportedNumber (..)
    , NumberShift
    , noShift
    , mkNumberShift
    , shiftFrom
    , shiftBy
    , toForge
    ) where

import Numeric.Natural (Natural)

import LarpTools.Forge.Types (ForgeNumber (..))


-- | A number as imported text or a local ref writes it.
newtype ImportedNumber = ImportedNumber {unImportedNumber :: Natural}
    deriving stock (Eq, Ord, Show)


-- | How a host numbers imports: from 'shiftFrom' on, 'shiftBy' higher.
-- Built by 'noShift' or 'mkNumberShift', so a shift always moves
-- something.
data NumberShift = NumberShift
    { from :: Natural
    , by :: Natural
    }
    deriving stock (Eq, Show)


-- | The host keeps the imported numbers.
noShift :: NumberShift
noShift = NumberShift {from = 0, by = 0}


-- | Numbers from @from@ on are @by@ higher; both above 0.
mkNumberShift :: Natural -> Natural -> Either String NumberShift
mkNumberShift from by
    | from == 0 = Left "number-shift: from must be above 0"
    | by == 0 = Left "number-shift: by must be above 0"
    | otherwise = Right NumberShift {from, by}


-- | The first imported number the host moved (0 for 'noShift').
shiftFrom :: NumberShift -> Natural
shiftFrom shift = shift.from


-- | How far it moved them.
shiftBy :: NumberShift -> Natural
shiftBy shift = shift.by


-- | An imported number as the host numbers it.
toForge :: NumberShift -> ImportedNumber -> ForgeNumber
toForge shift (ImportedNumber n)
    | shift.by > 0 && n >= shift.from = ForgeNumber $ n + shift.by
    | otherwise = ForgeNumber n
