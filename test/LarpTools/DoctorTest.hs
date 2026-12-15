{- | @doctor@ on the fakes: each check's outcome, the challenge derived from
the API's answers, and no second API call once the first was refused.
-}
module LarpTools.DoctorTest
    ( tests
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Effectful (runPureEff)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))

import Data.Map.Strict qualified as Map
import Data.Text qualified as T

import LarpTools.Assert (assertContains, assertPlainAscii, assertRight)
import LarpTools.Colour (PaletteColour (..))
import LarpTools.ColourAssert (assertColoured, assertUncoloured)
import LarpTools.Config (Config (..), HostConfig (..), Repos (..), parseConfig, selectHost)
import LarpTools.Config.Token (EnvVar (..), TokenError (..), TokenFound (..), TokenOrigin (..))
import LarpTools.Doctor
    ( Check (..)
    , DoctorInput (..)
    , DoctorReport
    , Outcome (..)
    , TokenStatus (..)
    , UserCheck (..)
    , checks
    , doctor
    , doctorPassed
    , renderDoctor
    , skipUser
    )
import LarpTools.Fake (FakeCall (..), World (..), emptyWorld, runFake, runGitFake, runServerFake)
import LarpTools.Forge.Error (ApiFailure (..))
import LarpTools.Forge.Types (HostId (..), Login (..), ServerVersion (..), apiPath, mkSha, repoGitUrl)
import LarpTools.Styled (plainText)


tests :: TestTree
tests =
    testGroup
        "Doctor"
        [ testCase "everything answers: every check passes (positive control)" $ do
            input <- doctorInput found
            (report, calls) <- runDoctor healthy input
            doctorPassed report @?= True
            outcomeOf "user" report @?= Pass "author-a"
            outcomeOf "version" report @?= Pass "17.0.2+gitea-1.22.0"
            isPass (outcomeOf "challenge" report) @?= True
            calls @?= [AskedVersion, AskedUser]
        , testCase "a challenged API fails the challenge check and asks once" $ do
            input <- doctorInput found
            (report, calls) <- runDoctor (healthy {blockedBy = Just $ ChallengeBlocked $ HostId "h"}) input
            doctorPassed report @?= False
            outcomeOf "user" report @?= Skip "the API did not answer /version"
            calls @?= [AskedVersion]
            isPass (outcomeOf "git" report) @?= True
            case outcomeOf "challenge" report of
                Fail text -> do
                    assertContains "host h" text
                    assertContains "exempt /api/" text
                    assertContains "will not imitate a browser" text
                    assertContains "Git works" text
                other -> assertFailure $ "expected the challenge to fail, got " <> show other
            assertContains "FAIL  challenge" $ plainText $ renderDoctor report
        , testCase "another API failure is not reported as a challenge" $ do
            input <- doctorInput found
            (report, _) <- runDoctor (healthy {version = Left $ ServerError (apiPath ["version"]) 502}) input
            outcomeOf "challenge" report @?= Skip "unknown: the API failed for another reason"
            doctorPassed report @?= False
        , testCase "no token: the token check fails and /user is not asked" $ do
            input <- doctorInput $ TokenMissing $ TokenUnset FromEnv (EnvVar "T") :| []
            (report, calls) <- runDoctor healthy input
            isPass (outcomeOf "token" report) @?= False
            outcomeOf "user" report @?= Skip "no token"
            calls @?= [AskedVersion]
            doctorPassed report @?= False
        , testCase "skipUser: no token, or /version failed; otherwise ask (pure)" $ do
            let up = Right $ ServerVersion "1"
                down = Left $ ServerError (apiPath ["version"]) 502
                missing = TokenMissing $ TokenUnset FromEnv (EnvVar "T") :| []
            skipUser found up @?= Nothing
            skipUser missing up @?= Just UserSkippedNoToken
            skipUser found down @?= Just UserSkippedApiDown
            skipUser missing down @?= Just UserSkippedNoToken
        , testCase "coloured: OK green, FAIL red, SKIP yellow; the words the same" $ do
            input <- doctorInput found
            (passing, _) <- runDoctor healthy input
            assertColoured Green "OK" $ renderDoctor passing
            (challenged, _) <- runDoctor (healthy {blockedBy = Just $ ChallengeBlocked $ HostId "h"}) input
            assertColoured Red "FAIL" $ renderDoctor challenged
            assertColoured Yellow "SKIP" $ renderDoctor challenged
            assertUncoloured "challenge" $ renderDoctor challenged
        , testCase "git failing while the API answers fails only the git check" $ do
            input <- doctorInput found
            (report, _) <- runDoctor (healthy {remoteHeads = Map.empty}) input
            map (isPass . (.outcome)) (checks report) @?= [True, True, False, True, True, True]
        ]
  where
    found = TokenFound $ FoundInEnv (EnvVar "T") FromEnv
    isPass = \case
        Pass _ -> True
        _ -> False


-- | A world where the API answers and the fork's git remote has a head.
healthy :: World
healthy =
    emptyWorld
        { version = Right $ ServerVersion "17.0.2+gitea-1.22.0"
        , user = Right $ Login "author-a"
        , remoteHeads =
            Map.fromList
                [("https://forge.test/o/f.git", either (error . T.unpack) id $ mkSha $ T.replicate 40 "a")]
        }


-- | Run @doctor@ on the fakes; what it prints is printable ASCII.
runDoctor :: World -> DoctorInput -> IO (DoctorReport, [FakeCall])
runDoctor world input = do
    let (report, _, calls) = runPureEff $ runFake world $ runGitFake $ runServerFake $ doctor input
    assertPlainAscii $ plainText $ renderDoctor report
    pure (report, calls)


doctorInput :: TokenStatus -> IO DoctorInput
doctorInput token = do
    config <-
        assertRight $
            parseConfig $
                T.unlines
                    [ "default-host = \"h\""
                    , "[hosts.h]"
                    , "url = \"https://forge.test\""
                    , "token-env = \"T\""
                    , "[hosts.h.repos]"
                    , "upstream = \"o/u\""
                    , "fork = \"o/f\""
                    ]
    host <- assertRight $ selectHost Nothing config.hosts
    -- The fake's remote is keyed by the URL the doctor derives.
    repoGitUrl host.baseUrl host.repos.fork @?= "https://forge.test/o/f.git"
    pure DoctorInput {configPath = "config.toml", host, token}


-- | The named check's outcome.
outcomeOf :: T.Text -> DoctorReport -> Outcome
outcomeOf name report = case filter ((== name) . (.name)) (checks report) of
    check : _ -> check.outcome
    [] -> error $ "no check named " <> T.unpack name
