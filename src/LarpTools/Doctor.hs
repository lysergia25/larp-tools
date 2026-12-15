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
    , skipUser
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

import LarpTools.Config (HostConfig (..), Repos (..))
import LarpTools.Config.Token (TokenError, TokenFound, describeTokenError, describeTokenFound)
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
import LarpTools.Styled (Emphasis (..), Styled, emphasise, justifyLeftStyled, plain, styledLines)


-- | What the doctor starts from: the config file, the host it checks, and
-- that host's token lookup.
data DoctorInput = DoctorInput
    { configPath :: FilePath
    , host :: HostConfig
    , token :: TokenStatus
    }


-- | Whether a token was found; the token itself is never part of a report.
data TokenStatus
    = TokenFound TokenFound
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
    git <- remoteHead $ repoGitUrl input.host.baseUrl input.host.repos.fork
    version <- getServerVersion
    user <- maybe (UserChecked <$> getCurrentUser) pure $ skipUser input.token version
    pure DoctorReport {input, git, version, user}


-- | Why @/user@ is not worth asking, if it is not: there is no token, or
-- @/version@ already failed.
skipUser :: TokenStatus -> Either ApiFailure ServerVersion -> Maybe UserCheck
skipUser token version = case (token, version) of
    (TokenMissing _, _) -> Just UserSkippedNoToken
    (_, Left _) -> Just UserSkippedApiDown
    (TokenFound _, Right _) -> Nothing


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
        TokenFound found -> Pass $ describeTokenFound found
        TokenMissing errs -> Fail $ T.intercalate "; " $ map describeTokenError $ NE.toList errs
    , Check "git" $ case report.git of
        Right sha -> Pass $ renderRepoRef host.repos.fork <> " HEAD " <> renderSha sha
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
    host = report.input.host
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


-- | The checks as aligned lines: @OK@, @FAIL@ or @SKIP@ (marked as a
-- pass, a failure or a warning), the check's name, and what it found.
renderDoctor :: DoctorReport -> Styled
renderDoctor = styledLines . map line . checks
  where
    line check =
        let (mark, detail) = case check.outcome of
                Pass d -> ("OK", d)
                Fail d -> ("FAIL", d)
                Skip d -> ("SKIP", d)
         in justifyLeftStyled 6 (emphasise (outcomeEmphasis check.outcome) mark) <> plain (T.justifyLeft 11 ' ' check.name <> detail)
    outcomeEmphasis = \case
        Pass _ -> Success
        Fail _ -> Failure
        Skip _ -> Warning


-- | No check failed; skips are not failures.
doctorPassed :: DoctorReport -> Bool
doctorPassed = not . any (isFail . (.outcome)) . checks
  where
    isFail = \case
        Fail _ -> True
        _ -> False
