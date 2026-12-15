{- | Assertions that name what they expected, for the whole suite. They
match constructors and fragments, never whole rendered text. 'lawCase'
runs one case of a check of the command-line laws (docs/agents/cli.md),
with the cases the code already breaks marked by name.
-}
module LarpTools.Assert
    ( assertRight
    , assertLeft
    , assertContains
    , assertNotContains
    , assertPlainAscii
    , assertPrintsAscii
    , notPlainAscii
    , lawCase
    ) where

import Control.Monad (when)
import Data.Char (ord)
import Data.Text (Text)
import GHC.Stack (HasCallStack)
import Test.Tasty (TestTree)
import Test.Tasty.HUnit (assertFailure, testCase)

import Data.Text qualified as T


-- | The 'Right' value, or a failure showing the 'Left'.
assertRight :: (HasCallStack, Show e) => Either e a -> IO a
assertRight = \case
    Right a -> pure a
    Left e -> assertFailure $ "expected Right, got Left " <> show e


-- | The 'Left' value, or a failure showing the 'Right'.
assertLeft :: (HasCallStack, Show a) => Either e a -> IO e
assertLeft = \case
    Left e -> pure e
    Right a -> assertFailure $ "expected Left, got Right " <> show a


-- | The text contains the fragment.
assertContains :: (HasCallStack) => Text -> Text -> IO ()
assertContains fragment text =
    if fragment `T.isInfixOf` text
        then pure ()
        else assertFailure $ "expected " <> show fragment <> " in " <> show text


-- | The text does not contain the fragment.
assertNotContains :: (HasCallStack) => Text -> Text -> IO ()
assertNotContains fragment text =
    when (fragment `T.isInfixOf` text) $ assertFailure $ "did not expect " <> show fragment <> " in " <> show text


-- | A report prints printable ASCII and newlines only (docs/agents/cli.md,
-- "ASCII in output"): no emoji, check marks, box drawing, tabs or
-- carriage returns.
assertPlainAscii :: (HasCallStack) => Text -> IO ()
assertPlainAscii text = case notPlainAscii text of
    [] -> pure ()
    bad -> assertFailure $ "not printable ASCII (offset, character): " <> show bad <> " in " <> show text


-- | What a run prints, its outcome rendered or its error described, is
-- printable ASCII and newlines ('assertPlainAscii').
assertPrintsAscii :: (HasCallStack) => (e -> Text) -> (a -> Text) -> Either e a -> IO ()
assertPrintsAscii describe render = assertPlainAscii . either describe render


-- | Each character outside printable ASCII and the newline, with its
-- offset in the text.
notPlainAscii :: Text -> [(Int, Char)]
notPlainAscii text = [(i, c) | (i, c) <- zip [0 ..] $ T.unpack text, c /= '\n', ord c < 0x20 || ord c > 0x7e]


-- | One case of a law check, named: the problems the check finds, where
-- none pass. A case the code already breaks carries why ('Just'): it
-- passes while the check still finds a problem and fails once it finds
-- none, so the mark comes off with the fix.
lawCase :: String -> Maybe String -> IO [Text] -> TestTree
lawCase name known check = case known of
    Nothing ->
        testCase name $
            check >>= \case
                [] -> pure ()
                problems -> assertFailure $ T.unpack $ T.unlines problems
    Just why ->
        testCase (name <> " [expected to fail: " <> why <> "]") $ do
            problems <- check
            when (null problems) $ assertFailure "the check passes now: remove this case from the known failures"
