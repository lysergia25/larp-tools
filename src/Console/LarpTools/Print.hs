{- | A report on stdout, coloured as @--color@, @NO_COLOR@ and whether
stdout is a terminal decide ("LarpTools.Colour"). The one place a
report is painted: JSON, logs on stderr and files never come here.
-}
module Console.LarpTools.Print
    ( putStyled
    ) where

import System.Environment (lookupEnv)
import System.IO (hIsTerminalDevice, stdout)

import Data.Text qualified as T
import Data.Text.IO qualified as T

import LarpTools.Cli.Types (Common (..))
import LarpTools.Colour (decideColour, paint)
import LarpTools.Styled (Styled)


-- | Print the report, coloured or not as this run decides.
putStyled :: Common -> Styled -> IO ()
putStyled common report = do
    noColour <- fmap T.pack <$> lookupEnv "NO_COLOR"
    terminal <- hIsTerminalDevice stdout
    T.putStr $ paint (decideColour common.colour noColour terminal) report
