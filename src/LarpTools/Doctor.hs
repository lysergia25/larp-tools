{- | @larp-tools doctor@: check that the configured host can be used, each
step on its own line. The checks run with read-only effects; whether the
API is behind a Cloudflare challenge is derived from the API's answers,
not asked separately, so the report costs at most two API calls.
-}
module LarpTools.Doctor
    ( DoctorInput (..)
    , TokenStatus (..)
    , DoctorReport (..)
    , UserCheck (..)
    , doctor
    , Check (..)
    , Outcome (..)
    , checks
    , renderDoctor
    , doctorPassed
    ) where

import Control.Monad (void)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Effectful (Eff, (:>))

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T

import LarpTools.Config (Config (..), HostConfig (..), Repos (..))
import LarpTools.Config.Token (EnvVar (..), TokenError, TokenOrigin, describeTokenError, renderTokenOrigin)
import LarpTools.Forge.Effect.Server (Server, getCurrentUser, getServerVersion)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Types
    ( HostId (..)
    , Login (..)
    , ServerVersion (..)
    , Sha
    , renderBaseUrl
    , renderRepoRef
    , renderSha
    , renderUserAgent
    , repoGitUrl
    )
import LarpTools.Git (Git, GitFailure, describeGitFailure, remoteHead)


-- | What the doctor starts from: a loaded config and the token lookup.
data DoctorInput = DoctorInput
    { configPath :: FilePath
    , config :: Config
    , token :: TokenStatus
    }


-- | Whether a token was found; the token itself is never part of a report.
data TokenStatus
    = TokenFound TokenOrigin
    | TokenMissing (NonEmpty TokenError)
    deriving stock (Eq, Show)


-- | What each check found.
data DoctorReport = DoctorReport
    { input :: DoctorInput
    , git :: Either GitFailure Sha
    -- ^ The fork's @HEAD@, over git.
    , version :: Either ApiFailure ServerVersion
    , user :: UserCheck
    }


-- | The token's user, or why it was not asked for.
data UserCheck
    = UserChecked (Either ApiFailure Login)
    | -- | No token to ask with.
      UserSkippedNoToken
    | -- | @/version@ already failed; @/user@ would fail the same way.
      UserSkippedApiDown
    deriving stock (Eq, Show)


-- | Run the checks: git first (it works when the API is challenged), then
-- @/version@, then @/user@ when there is a token and the API answered.
doctor :: (Server :> es, Git :> es) => DoctorInput -> Eff es DoctorReport
doctor input = do
    git <- remoteHead $ repoGitUrl input.config.host.baseUrl input.config.repos.fork
    version <- getServerVersion
    user <- case (input.token, version) of
        (TokenMissing _, _) -> pure UserSkippedNoToken
        (_, Left _) -> pure UserSkippedApiDown
        (TokenFound _, Right _) -> UserChecked <$> getCurrentUser
    pure DoctorReport {input, git, version, user}


-- | One line of the report.
data Check = Check
    { name :: Text
    , outcome :: Outcome
    }
    deriving stock (Eq, Show)


-- | A check's result and what it found.
data Outcome
    = Pass Text
    | Fail Text
    | Skip Text
    deriving stock (Eq, Show)


-- | The report as checks, in the order they ran.
checks :: DoctorReport -> [Check]
checks report =
    [ Check "config" $
        Pass $
            T.pack report.input.configPath
                <> ": host "
                <> host.hostId.unHostId
                <> ", "
                <> renderBaseUrl host.baseUrl
                <> ", user agent "
                <> renderUserAgent host.userAgent
    , Check "token" $ case report.input.token of
        TokenFound origin ->
            Pass $ host.tokenEnv.unEnvVar <> " found (" <> renderTokenOrigin origin <> "; not shown)"
        TokenMissing errs -> Fail $ T.intercalate "; " $ map describeTokenError $ NE.toList errs
    , Check "git" $ case report.git of
        Right sha -> Pass $ renderRepoRef report.input.config.repos.fork <> " HEAD " <> renderSha sha
        Left failure -> Fail $ describeGitFailure failure
    , Check "version" $ either apiFail (Pass . (.unServerVersion)) report.version
    , Check "user" $ case report.user of
        UserChecked (Right login) -> Pass login.unLogin
        UserChecked (Left failure) -> apiFail failure
        UserSkippedNoToken -> Skip "no token"
        UserSkippedApiDown -> Skip "the API did not answer /version"
    , Check "challenge" challenge
    ]
  where
    host = report.input.config.host
    apiFail = \case
        ChallengeBlocked _ -> Fail "challenged (see the challenge line)"
        failure -> Fail $ describeApiFailure failure
    apiResults = report.version *> userResult
    userResult = case report.user of
        UserChecked result -> void result
        _ -> Right ()
    challenge = case apiResults of
        Left blocked@(ChallengeBlocked _) ->
            Fail $
                describeApiFailure blocked
                    <> either (const " Git failed too.") (const " Git works.") report.git
        Left _ -> Skip "unknown: the API failed for another reason"
        Right () -> Pass $ "none: the API answered " <> renderUserAgent host.userAgent


-- | The checks as aligned lines: @OK@, @FAIL@ or @SKIP@, the check's name,
-- and what it found.
renderDoctor :: DoctorReport -> Text
renderDoctor = T.unlines . map line . checks
  where
    line check =
        let (mark, detail) = case check.outcome of
                Pass d -> ("OK", d)
                Fail d -> ("FAIL", d)
                Skip d -> ("SKIP", d)
         in T.justifyLeft 6 ' ' mark <> T.justifyLeft 11 ' ' check.name <> detail


-- | No check failed; skips are not failures.
doctorPassed :: DoctorReport -> Bool
doctorPassed = not . any (isFail . (.outcome)) . checks
  where
    isFail = \case
        Fail _ -> True
        _ -> False
