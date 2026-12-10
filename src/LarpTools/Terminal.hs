{- | Output for the owner's terminal: at most 80 columns of printable
ASCII (its font has little else). Every text report goes through
'fitLine'.
-}
module LarpTools.Terminal
    ( fitLine
    ) where

import Data.Char (isAscii, isPrint)
import Data.Text (Text)

import Data.Text qualified as T


-- | A line as the terminal gets it: printable ASCII only (anything else
-- becomes @?@), and a line past 80 columns broken at a space (or at 80),
-- the rest under where its first value starts (after the first run of two
-- or more spaces, within 24 columns; else 4 past its own indent).
fitLine :: Text -> [Text]
fitLine raw = go (T.map ascii raw)
  where
    ascii c = if isAscii c && isPrint c then c else '?'
    leading = T.length $ T.takeWhile (== ' ') raw
    indent = case [i + 2 | i <- [0 .. 22], T.take 2 (T.drop i raw) == "  "] of
        i : _ -> T.length (T.takeWhile (== ' ') (T.drop i raw)) + i
        [] -> leading + 4
    go t
        | T.length t <= 80 = [t]
        | otherwise =
            let (lineText, rest) = breakAt t
             in lineText : go (T.replicate indent " " <> T.stripStart rest)
    breakAt t =
        let window = T.take 81 t
            cut = case T.breakOnEnd " " window of
                (before, _) | T.length before > indent + 1 -> T.length before - 1
                _ -> 80
         in (T.stripEnd $ T.take cut t, T.drop cut t)
