{- | @--settings@: the owner's settings by default (as today's hand runs
used them), what follows from Wine and the vendor, every key read and
written back, and the refusals.
-}
module LarpTools.Shader.SettingsTest
    ( tests
    ) where

import Hedgehog (Gen, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Hedgehog.Gen qualified as Gen

import LarpTools.Assert (assertContains, assertLeft, assertRight)
import LarpTools.Shader.Settings
    ( Settings (..)
    , SettingsSpec (..)
    , Vendor (..)
    , Wave (..)
    , noOverrides
    , parseSettingsSpec
    , renderSettingsSpec
    , resolveSettings
    , settingsArgs
    )


tests :: TestTree
tests =
    testGroup
        "Shader.Settings"
        [ testCase "nothing named: the owner's Wine set (wave 32, NVIDIA, single return, point loads, both switches off)" $
            resolveSettings noOverrides @?= Settings Wave32 Nvidia True True False False
        , testCase "off Wine: no single return, no point loads, both switches on (Windows' defaults)" $ do
            spec <- assertRight $ parseSettingsSpec "wine=off"
            resolveSettings spec @?= Settings Wave32 Nvidia False False True True
        , testCase "point loads follow NVIDIA under Wine only" $ do
            amd <- assertRight $ parseSettingsSpec "vendor=amd,wave=64"
            resolveSettings amd @?= Settings Wave64 Amd True False False False
            nvidia <- assertRight $ parseSettingsSpec "vendor=nvidia"
            pointLoads (resolveSettings nvidia) @?= True
        , testCase "a named switch wins over what Wine implies" $ do
            spec <- assertRight $ parseSettingsSpec " loop-exit = on , join-edges=on,point-loads=off,single-return=off"
            resolveSettings spec @?= Settings Wave32 Nvidia False False True True
        , testCase "refusals name the key" $ do
            assertContains "wave" =<< assertLeft (parseSettingsSpec "wave=48")
            assertContains "vendor" =<< assertLeft (parseSettingsSpec "vendor=intel")
            assertContains "loop-exit: on or off" =<< assertLeft (parseSettingsSpec "loop-exit=yes")
            assertContains "unknown setting colour" =<< assertLeft (parseSettingsSpec "colour=red")
            assertContains "given twice" =<< assertLeft (parseSettingsSpec "wave=32,wave=64")
            assertContains "KEY=VALUE" =<< assertLeft (parseSettingsSpec "wave")
            assertContains "KEY=VALUE" =<< assertLeft (parseSettingsSpec "")
        , testCase "the adapter gets every setting, on or off" $
            settingsArgs (Settings Wave64 OtherVendor True False True False)
                @?= [ "--wave"
                    , "64"
                    , "--vendor"
                    , "other"
                    , "--single-return"
                    , "on"
                    , "--point-loads"
                    , "off"
                    , "--loop-exit"
                    , "on"
                    , "--join-edges"
                    , "off"
                    ]
        , testProperty "a spec written and read back is itself" $ property $ do
            spec <- forAll specs
            let text = renderSettingsSpec spec
            if spec == noOverrides
                then text === ""
                else parseSettingsSpec text === Right spec
        ]


specs :: Gen SettingsSpec
specs =
    SettingsSpec
        <$> Gen.maybe Gen.enumBounded
        <*> Gen.maybe Gen.enumBounded
        <*> Gen.maybe Gen.bool
        <*> Gen.maybe Gen.bool
        <*> Gen.maybe Gen.bool
        <*> Gen.maybe Gen.bool
        <*> Gen.maybe Gen.bool
