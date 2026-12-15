{- | Output for the owner's terminal: at most 80 columns of printable
ASCII (its font has little else). Every text report goes through
'fitLine'; its marks ("LarpTools.Styled") stay on their words.
-}
module LarpTools.Terminal
    ( fitLine
    ) where

import Data.Char (isAscii, isPrint)

import Data.Text qualified as T

import LarpTools.Styled
    ( Styled
    , dropStyled
    , mapStyled
    , plain
    , plainText
    , stripEndStyled
    , stripStartStyled
    , styledLength
    , takeStyled
    )


-- | A line as the terminal gets it: printable ASCII only (anything else
-- becomes @?@), and a line past 80 columns broken at a space (or at 80),
-- the rest under where its first value starts (after the first run of two
-- or more spaces, within 24 columns; else 4 past its own indent).
fitLine :: Styled -> [Styled]
fitLine styled = go (mapStyled ascii styled)
  where
    raw = plainText styled
    ascii c = if isAscii c && isPrint c then c else '?'
    leading = T.length $ T.takeWhile (== ' ') raw
    indent = case [i + 2 | i <- [0 .. 22], T.take 2 (T.drop i raw) == "  "] of
        i : _ -> T.length (T.takeWhile (== ' ') (T.drop i raw)) + i
        [] -> leading + 4
    go t
        | styledLength t <= 80 = [t]
        | otherwise =
            let (lineText, rest) = breakAt t
             in lineText : go (plain (T.replicate indent " ") <> stripStartStyled rest)
    breakAt t =
        let window = T.take 81 (plainText t)
            cut = case T.breakOnEnd " " window of
                (before, _) | T.length before > indent + 1 -> T.length before - 1
                _ -> 80
         in (stripEndStyled $ takeStyled cut t, dropStyled cut t)
