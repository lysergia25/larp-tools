{- | Assertions that name what they expected, for the whole suite. They
match constructors and fragments, never whole rendered text.
-}
module LarpTools.Assert
    ( assertRight
    , assertLeft
    , assertContains
    , assertNotContains
    ) where

import Control.Monad (when)
import Data.Text (Text)
import GHC.Stack (HasCallStack)
import Test.Tasty.HUnit (assertFailure)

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
