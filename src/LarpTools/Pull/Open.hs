{- | @larp-tools pr open@ and @pr ready@: open a pull request from a branch
of the host's fork into its upstream, as a draft or not, and turn a draft
of ours into a ready one; only when it is safe to, and proven to have
landed as planned.

@pr open@ checks, before any write: the title and body pass the privacy
scan and the body has one line per paragraph (before any request); the
branch is on the fork at the commit given; the base branch is on the
upstream; and no open pull request comes from that branch already. Then
it opens the pull request and reads it back: number, head, base,
title, body, the forge's draft reading, state and author. A draft is
GitHub's draft flag, or on Forgejo a title with
'LarpTools.Pull.Draft.draftMark' ('storedTitle').

@pr ready@ checks the pull request is open, ours, and a draft, then
clears the draft: on GitHub its flag (GraphQL's
@markPullRequestReadyForReview@), on Forgejo by sending the title
without its default prefix; and reads back the title and the draft
reading (and that nothing else moved).

Every decision is pure ('checkText', 'planOpen', 'planReady',
'comparePull'); the commands gather, decide, then carry out.
-}
module LarpTools.Pull.Open
    ( -- * Inputs and outcomes
      OpenInput (..)
    , ReadyInput (..)
    , Outcome (..)
    , openPull
    , readyPull
    , renderOutcome

      -- * Decisions
    , checkText
    , OpenFacts (..)
    , OpenPlan (..)
    , planOpen
    , ReadyPlan (..)
    , ReadyStep (..)
    , planReady
    , Expected (..)
    , PullMismatch (..)
    , comparePull

      -- * Errors
    , PullError (..)
    , pullExitCode
    , describePullError
    ) where

import Control.Monad (unless, when)
import Control.Monad.Trans.Except (ExceptT (..), except, runExceptT)
import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import Effectful (Eff, (:>))

import Data.Aeson qualified as Aeson
import Data.ByteString.Lazy qualified as LBS
import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE

import LarpTools.Body (normalizeBody)
import LarpTools.Forge.Effect.PullWrites (PullWrites, createPull, editPullTitle, markReady)
import LarpTools.Forge.Effect.Pulls (Pulls, getPull, listPulls)
import LarpTools.Forge.Effect.Refs (Refs, getBranchCommit)
import LarpTools.Forge.Effect.Server (Server, getCurrentUser)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Pull
    ( BranchHead (..)
    , Head (..)
    , NewPull (..)
    , PrState (..)
    , PullFilter (..)
    , PullQuery (..)
    , PullRequest (..)
    )
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , Login (..)
    , Owner (..)
    , RepoRef (..)
    , Sha
    , renderRepoRef
    , renderSha
    )
import LarpTools.Forge.Wire (encodeNewPull, encodeTitleEdit)
import LarpTools.Forge.Wire.GitHub qualified as GitHub
import LarpTools.Forge.WriteFailure (WriteFailure, classifyWrite, describeWriteFailure, writeExitCode)
import LarpTools.Pull.Draft (hasDraftPrefix, readyTitle, storedTitle)
import LarpTools.Review.Privacy (PrivacyHit, Term, describeHit, scan, scanTitle)
import LarpTools.Review.Wrap (WrappedLine, describeWrapped, wrappedLines)


-- | What @pr open@ opens, and the checks' settings.
data OpenInput = OpenInput
    { forge :: ForgeKind
    -- ^ How the host marks a draft.
    , upstream :: RepoRef
    -- ^ Where the pull request goes.
    , fork :: RepoRef
    -- ^ Where its branch is.
    , headBranch :: BranchName
    , commit :: Sha
    -- ^ The branch must be at this commit.
    , base :: BranchName
    , title :: Text
    -- ^ Without a draft prefix: 'draft' adds it.
    , body :: Text
    , draft :: Bool
    , terms :: [Term]
    , dryRun :: Bool
    -- ^ Check everything, then show what would be sent instead of sending.
    }
    deriving stock (Eq, Show)


-- | What @pr ready@ changes.
data ReadyInput = ReadyInput
    { forge :: ForgeKind
    -- ^ How the host marks a draft.
    , upstream :: RepoRef
    , number :: ForgeNumber
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | How a run ended without an error.
data Outcome
    = -- | Opened, or made ready, and read back as planned.
      Done PullRequest
    | -- | @--dry-run@ of @pr open@: every check passed; this is what would
      -- be sent.
      WouldOpen OpenPlan
    | -- | @--dry-run@ of @pr ready@.
      WouldReady ReadyPlan
    deriving stock (Eq, Show)


-- | Open a pull request: check, open, read back.
openPull
    :: (Pulls :> es, Refs :> es, Server :> es, PullWrites :> es)
    => OpenInput
    -> Eff es (Either PullError Outcome)
openPull input = runExceptT $ do
    except $ checkText input.terms input.title input.body
    me <- gather getCurrentUser
    headTip <- optional $ getBranchCommit input.fork input.headBranch
    baseTip <- optional $ getBranchCommit input.upstream input.base
    fromHead <-
        gather $
            listPulls input.upstream PullQuery {state = OnlyOpen, poster = Nothing, headBranch = Just input.headBranch}
    plan <- except $ planOpen input OpenFacts {me, headTip, baseTip, fromHead}
    if input.dryRun
        then pure $ WouldOpen plan
        else do
            created <- ExceptT $ either (Left . WriteFailed . classifyWrite) Right <$> createPull plan.upstream plan.new
            readBack plan.upstream created.number plan.expected


-- | Turn a draft of ours into a ready pull request: check, clear the
-- draft, read back.
readyPull
    :: (Pulls :> es, Server :> es, PullWrites :> es)
    => ReadyInput
    -> Eff es (Either PullError Outcome)
readyPull input = runExceptT $ do
    me <- gather getCurrentUser
    pull <- gather $ getPull input.upstream input.number
    plan <- except $ planReady input me pull
    if input.dryRun
        then pure $ WouldReady plan
        else do
            let write = case plan.step of
                    RetitleTo title -> editPullTitle plan.upstream plan.number title
                    ClearDraftFlag -> markReady plan.upstream plan.number
            _ <- ExceptT $ either (Left . WriteFailed . classifyWrite) Right <$> write
            readBack plan.upstream plan.number plan.expected


-- | Read the pull request and compare it with the plan.
readBack :: (Pulls :> es) => RepoRef -> ForgeNumber -> Expected -> ExceptT PullError (Eff es) Outcome
readBack repo number expected = do
    pull <- ExceptT $ either (Left . ReadBackUnreadable number) Right <$> getPull repo number
    case comparePull expected pull of
        [] -> pure $ Done pull
        ms -> except $ Left $ ReadBackMismatch number ms


-- | A read before any write; its failure stops the run.
gather :: Eff es (Either ApiFailure a) -> ExceptT PullError (Eff es) a
gather call = ExceptT $ either (Left . ReadFailed) Right <$> call


-- | A read where 'NotFound' is an answer: 'Nothing'.
optional :: Eff es (Either ApiFailure a) -> ExceptT PullError (Eff es) (Maybe a)
optional call =
    ExceptT $
        call >>= \case
            Right a -> pure $ Right $ Just a
            Left (NotFound _) -> pure $ Right Nothing
            Left failure -> pure $ Left $ ReadFailed failure


-- | Before any request: a title on one line with no spaces around it and
-- no draft prefix of its own (the forge would read it as a draft), a body
-- with one line per paragraph, and neither holding a privacy term.
checkText :: [Term] -> Text -> Text -> Either PullError ()
checkText terms title body = do
    when (T.null title) $ Left $ BadTitle "the title is empty"
    when (T.any (`elem` ['\n', '\r']) title) $ Left $ BadTitle "the title has a line break"
    when (T.strip title /= title) $ Left $ BadTitle "the title starts or ends with a space"
    when (hasDraftPrefix title) $
        Left $
            BadTitle "the title starts with a draft prefix (WIP: or [WIP]); give it without, and --draft for a draft"
    mapM_ (Left . WrappedBody) $ NE.nonEmpty $ wrappedLines body
    mapM_ (Left . PrivacyHits) $ NE.nonEmpty $ scanTitle terms title <> scan terms body []


-- | What 'planOpen' decides from.
data OpenFacts = OpenFacts
    { me :: Login
    -- ^ Who the token is: the pull request's author.
    , headTip :: Maybe Sha
    -- ^ The branch's commit on the fork; 'Nothing' when there is no such
    -- branch.
    , baseTip :: Maybe Sha
    -- ^ The base branch's commit on the upstream, likewise.
    , fromHead :: [PullRequest]
    -- ^ Open pull requests whose head branch has the name, in any
    -- repository.
    }
    deriving stock (Eq, Show)


-- | The pull request to open, and what it must read back as.
data OpenPlan = OpenPlan
    { forge :: ForgeKind
    , upstream :: RepoRef
    , new :: NewPull
    , expected :: Expected
    }
    deriving stock (Eq, Show)


-- | The pull request to open, or why not, checked in this order: the
-- branch is on the fork at the commit; the base is on the upstream; no
-- open pull request comes from the fork's branch already (the forge
-- filters by name only, so others' branches of that name are ignored).
planOpen :: OpenInput -> OpenFacts -> Either PullError OpenPlan
planOpen input facts = do
    tip <- maybe (Left $ BranchMissing input.fork input.headBranch) Right facts.headTip
    unless (tip == input.commit) $ Left $ BranchNotAt input.headBranch tip input.commit
    when (null facts.baseTip) $ Left $ BranchMissing input.upstream input.base
    case NE.nonEmpty [p.number | p <- facts.fromHead, fromOurBranch p] of
        Just open -> Left $ AlreadyOpen open
        Nothing -> Right ()
    Right
        OpenPlan
            { forge = input.forge
            , upstream = input.upstream
            , new =
                NewPull
                    { headOwner = Login input.fork.owner.unOwner
                    , headBranch = input.headBranch
                    , base = input.base
                    , title = input.title
                    , body = input.body
                    , draft = input.draft
                    }
            , expected =
                Expected
                    { author = facts.me
                    , head = FromBranch BranchHead {repo = input.fork, branch = input.headBranch, sha = input.commit}
                    , base = input.base
                    , title = storedTitle input.forge input.draft input.title
                    , body = input.body
                    , draft = input.draft
                    }
            }
  where
    fromOurBranch p = case p.head of
        FromBranch b -> b.repo == input.fork && b.branch == input.headBranch
        _ -> False


-- | How a draft becomes ready, and what the pull request must read back
-- as.
data ReadyPlan = ReadyPlan
    { forge :: ForgeKind
    , upstream :: RepoRef
    , number :: ForgeNumber
    , step :: ReadyStep
    , expected :: Expected
    }
    deriving stock (Eq, Show)


-- | The write that clears a draft.
data ReadyStep
    = -- | Forgejo: the title without its draft prefix.
      RetitleTo Text
    | -- | GitHub: clear the draft flag.
      ClearDraftFlag
    deriving stock (Eq, Show)


-- | The ready step, or why not: the pull request is open, ours, and a
-- draft in the forge's reading; on Forgejo its title starts with a
-- default prefix and has something after it.
planReady :: ReadyInput -> Login -> PullRequest -> Either PullError ReadyPlan
planReady input me pull = do
    unless (pull.state == Open) $ Left $ NotOpen pull.state
    unless (pull.author == me) $ Left $ NotOurs pull.author
    unless pull.draft $ Left NotADraft
    (step, title) <- case input.forge of
        GitHub -> Right (ClearDraftFlag, pull.title)
        Forgejo -> do
            title <- maybe (Left $ UnknownDraftPrefix pull.title) Right $ readyTitle pull.title
            when (T.null title) $ Left $ UnknownDraftPrefix pull.title
            Right (RetitleTo title, title)
    Right
        ReadyPlan
            { forge = input.forge
            , upstream = input.upstream
            , number = input.number
            , step
            , expected =
                Expected
                    { author = pull.author
                    , head = pull.head
                    , base = pull.baseRef
                    , title
                    , body = pull.body
                    , draft = False
                    }
            }


-- | What a pull request must read back as (and be open).
data Expected = Expected
    { author :: Login
    , head :: Head
    , base :: BranchName
    , title :: Text
    , body :: Text
    , draft :: Bool
    }
    deriving stock (Eq, Show)


-- | How a read-back differs.
data PullMismatch
    = StateDiffers PrState
    | AuthorDiffers Login
    | HeadDiffers Head
    | BaseDiffers BranchName
    | TitleDiffers Text
    | BodyDiffers Text
    | DraftDiffers Bool
    deriving stock (Eq, Show)


-- | Every way the pull request differs from what was planned. The body
-- is compared as 'normalizeBody' leaves it (line endings, trailing
-- spaces, end blank lines); the title exactly.
comparePull :: Expected -> PullRequest -> [PullMismatch]
comparePull expected pull =
    [StateDiffers pull.state | pull.state /= Open]
        <> [AuthorDiffers pull.author | pull.author /= expected.author]
        <> [HeadDiffers pull.head | pull.head /= expected.head]
        <> [BaseDiffers pull.baseRef | pull.baseRef /= expected.base]
        <> [TitleDiffers pull.title | pull.title /= expected.title]
        <> [BodyDiffers pull.body | normalizeBody pull.body /= normalizeBody expected.body]
        <> [DraftDiffers pull.draft | pull.draft /= expected.draft]


-- | Why nothing was done, or why what was done needs a person.
data PullError
    = BadTitle Text
    | WrappedBody (NonEmpty WrappedLine)
    | PrivacyHits (NonEmpty PrivacyHit)
    | -- | A read before any write failed.
      ReadFailed ApiFailure
    | BranchMissing RepoRef BranchName
    | -- | The branch, where it is, and where it must be.
      BranchNotAt BranchName Sha Sha
    | AlreadyOpen (NonEmpty ForgeNumber)
    | NotOpen PrState
    | NotOurs Login
    | NotADraft
    | -- | A draft by the forge's reading whose title has no default prefix
      -- (or nothing after it).
      UnknownDraftPrefix Text
    | WriteFailed WriteFailure
    | ReadBackUnreadable ForgeNumber ApiFailure
    | ReadBackMismatch ForgeNumber [PullMismatch]
    deriving stock (Eq, Show)


-- | 1 a read failed (nothing written), 2 a bad title or body, 3 refused
-- (nothing written), 4 privacy, 5 written (or maybe) and not as planned:
-- check it by hand.
pullExitCode :: PullError -> Int
pullExitCode = \case
    BadTitle _ -> 2
    WrappedBody _ -> 2
    PrivacyHits _ -> 4
    ReadFailed _ -> 1
    BranchMissing _ _ -> 3
    BranchNotAt {} -> 3
    AlreadyOpen _ -> 3
    NotOpen _ -> 3
    NotOurs _ -> 3
    NotADraft -> 3
    UnknownDraftPrefix _ -> 3
    WriteFailed failure -> writeExitCode failure
    ReadBackUnreadable _ _ -> 5
    ReadBackMismatch _ _ -> 5


-- | Lines for a person.
describePullError :: PullError -> Text
describePullError = \case
    BadTitle why -> why <> "; nothing sent"
    WrappedBody ws -> T.unlines $ describeWrapped (toList ws) <> ["nothing sent"]
    PrivacyHits hits -> T.unlines $ "privacy scan hit in the title or body; nothing sent:" : map describeHit (toList hits)
    ReadFailed failure -> "a read failed; nothing written: " <> describeApiFailure failure
    BranchMissing repo branch -> "no branch " <> branch.unBranchName <> " on " <> renderRepoRef repo <> "; nothing written"
    BranchNotAt branch tip wanted ->
        "branch "
            <> branch.unBranchName
            <> " is at "
            <> renderSha tip
            <> ", not "
            <> renderSha wanted
            <> "; push it first; nothing written"
    AlreadyOpen numbers ->
        "an open pull request already comes from this branch: "
            <> T.unwords (map numberText $ toList numbers)
            <> "; nothing written"
    NotOpen state -> "the pull request is " <> stateName state <> "; nothing written"
    NotOurs author -> "the pull request is " <> author.unLogin <> "'s, not ours; nothing written"
    NotADraft -> "the pull request is not a draft; nothing written"
    UnknownDraftPrefix title ->
        "the forge reads the pull request as a draft, but its title has no default prefix (WIP: or [WIP]) to remove: "
            <> title
            <> "; change it by hand; nothing written"
    WriteFailed failure -> describeWriteFailure failure
    ReadBackUnreadable number failure ->
        "ERROR: pull request " <> numberText number <> " was written but could not be read back: " <> describeApiFailure failure
    ReadBackMismatch number ms ->
        T.unlines $
            ("ERROR: pull request " <> numberText number <> " was written but differs from what was planned; fix it by hand:")
                : map mismatch ms
  where
    stateName = \case
        Open -> "open"
        Closed -> "closed"
        Merged -> "merged"
    mismatch = \case
        StateDiffers state -> "  it is " <> stateName state
        AuthorDiffers who -> "  its author is " <> who.unLogin
        HeadDiffers h -> "  its head is " <> headText h
        BaseDiffers b -> "  its base is " <> b.unBranchName
        TitleDiffers t -> "  its title is " <> t
        BodyDiffers b -> "  its body differs; first line: " <> T.takeWhile (/= '\n') (normalizeBody b)
        DraftDiffers d -> "  the forge reads it as " <> (if d then "a draft" else "not a draft")
    headText = \case
        FromBranch b -> renderRepoRef b.repo <> ":" <> b.branch.unBranchName <> " at " <> renderSha b.sha
        FrozenImport sha -> "an import at " <> renderSha sha
        HeadRepoGone branch sha -> branch.unBranchName <> " (repository gone) at " <> renderSha sha


-- | A done pull request as @PR #N draft|ready SHA BASE URL@; a dry run as
-- the request it would send.
renderOutcome :: Outcome -> Text
renderOutcome = \case
    Done pull ->
        T.unwords
            [ "PR"
            , numberText pull.number
            , if pull.draft then "draft" else "ready"
            , headSha pull.head
            , pull.baseRef.unBranchName
            , pull.url
            ]
            <> "\n"
    WouldOpen plan ->
        T.unlines
            [ "dry run: every check passed; nothing was sent. It would send:"
            , "POST /repos/" <> renderRepoRef plan.upstream <> "/pulls"
            , json $ case plan.forge of
                Forgejo -> encodeNewPull plan.new
                GitHub -> GitHub.encodeNewPull plan.new
            ]
    WouldReady plan ->
        T.unlines $
            "dry run: every check passed; nothing was sent. It would send:"
                : case plan.step of
                    RetitleTo title ->
                        [ "PATCH /repos/" <> renderRepoRef plan.upstream <> "/pulls/" <> T.pack (show plan.number.unForgeNumber)
                        , json $ encodeTitleEdit title
                        ]
                    ClearDraftFlag ->
                        [ "POST /graphql markPullRequestReadyForReview for " <> renderRepoRef plan.upstream <> "#" <> T.pack (show plan.number.unForgeNumber)
                        , GitHub.readyMutation
                        ]
  where
    json = TE.decodeUtf8With TE.lenientDecode . LBS.toStrict . Aeson.encode
    headSha = \case
        FromBranch b -> renderSha b.sha
        FrozenImport sha -> renderSha sha
        HeadRepoGone _ sha -> renderSha sha


numberText :: ForgeNumber -> Text
numberText number = "#" <> T.pack (show number.unForgeNumber)
