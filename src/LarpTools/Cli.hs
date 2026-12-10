{-# LANGUAGE DeriveDataTypeable #-}

{- | The command line, parsed purely with cmdargs' Annotate interface into
an 'Invocation'. cmdargs needs a record-per-mode type ('Args'); it stays
in this module, and the rest of the tool sees only 'Invocation'.
-}
module LarpTools.Cli
    ( Invocation (..)
    , Command (..)
    , DoctorScope (..)
    , WatchOptions (..)
    , ReviewPostOptions (..)
    , FetchBaseOptions (..)
    , ReleaseAction (..)
    , ReleaseOptions (..)
    , PullOpenOptions (..)
    , PullReadyOptions (..)
    , CommentOptions (..)
    , ReviewRequestOptions (..)
    , ReviewDismissOptions (..)
    , Parsed (..)
    , parseArgs
    , parseTime
    ) where

import Control.Applicative ((<|>))
import Data.Data (Data)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (isJust)
import Data.Time (UTCTime, zonedTimeToUTC)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Data.Version (showVersion)
import Numeric.Natural (Natural)
import System.Console.CmdArgs.Annotate (Annotate ((:=)), record, (+=))
import System.Console.CmdArgs.Explicit
    ( HelpFormat (HelpFormatDefault)
    , Mode (..)
    , flagHelpSimple
    , flagVersion
    , helpText
    , process
    , toGroup
    )
import System.Console.CmdArgs.Implicit (Ann, CmdArgs (..), cmdArgsMode_)
import Text.Read (readMaybe)

import Data.Text qualified as T
import System.Console.CmdArgs.Implicit qualified as CmdArgs

import Data.Text (Text)

import LarpTools.Forge.Release (ReleaseId (..))
import LarpTools.Forge.Review (ReviewEvent (..), ReviewId (..))
import LarpTools.Forge.Types
    ( BranchName (..)
    , ForgeNumber (..)
    , HostId (..)
    , Login (..)
    , RepoRef
    , Sha
    , ShaPrefix
    , Tag (..)
    , mkSha
    , mkShaPrefix
    , parseRepoRef
    )
import LarpTools.Log (Verbosity (..))
import LarpTools.Release.Spec (AssetKind (..))
import Paths_larp_tools (version)


-- | What to run, and the options every command shares.
data Invocation = Invocation
    { configFile :: Maybe FilePath
    -- ^ Instead of the default config path.
    , selectedHost :: Maybe HostId
    -- ^ Instead of the config's default host.
    , verbosity :: Verbosity
    , command :: Command
    }
    deriving stock (Eq, Show)


-- | The commands.
data Command
    = -- | Check config, token, git and the API, and report a challenge.
      Doctor DoctorScope
    | -- | Report what is new on the pull requests we follow.
      Watch WatchOptions
    | -- | Post a review, checked before and read back after.
      ReviewPost ReviewPostOptions
    | -- | Download and verify upstream's official zips of a release.
      FetchBase FetchBaseOptions
    | -- | Create, update or read back our release on the fork.
      Release ReleaseAction ReleaseOptions
    | -- | Open a pull request from a branch of the fork.
      PullOpen PullOpenOptions
    | -- | Turn a draft of ours into a ready pull request.
      PullReady PullReadyOptions
    | -- | Comment in a thread's conversation.
      CommentPost CommentOptions
    | -- | Ask users to review a pull request.
      ReviewRequest ReviewRequestOptions
    | -- | Dismiss a review on one of our pull requests.
      ReviewDismiss ReviewDismissOptions
    deriving stock (Eq, Show)


-- | Which hosts @doctor@ checks.
data DoctorScope
    = -- | The one the run uses: @--host@, or the default.
      SelectedHost
    | -- | Every configured host.
      AllHosts
    deriving stock (Eq, Show)


-- | @watch@'s options.
data WatchOptions = WatchOptions
    { waitSeconds :: Maybe Natural
    -- ^ Check every so many seconds until there is news.
    , watchlistFile :: Maybe FilePath
    -- ^ Others' threads to follow (see 'LarpTools.Watch.parseWatchlist').
    , sinceTime :: Maybe UTCTime
    -- ^ Look back to this time instead of the last check's start.
    , extra :: [ForgeNumber]
    -- ^ More threads to follow, this run only.
    }
    deriving stock (Eq, Show)


-- | @review post@'s options: post-review.sh's arguments, in its order.
data ReviewPostOptions = ReviewPostOptions
    { number :: ForgeNumber
    , event :: ReviewEvent
    , expectedHead :: ShaPrefix
    , bodyFile :: FilePath
    , commentsFile :: Maybe FilePath
    , seenAfter :: Maybe UTCTime
    , dryRun :: Bool
    , allow :: Maybe Text
    -- ^ A configured privacy term to let through, spelled as configured.
    }
    deriving stock (Eq, Show)


-- | @fetch-base@'s options.
data FetchBaseOptions = FetchBaseOptions
    { tag :: Tag
    , into :: FilePath
    , kinds :: NonEmpty AssetKind
    -- ^ Both kinds unless @--only@ names one.
    , upstreamGuard :: Maybe RepoRef
    -- ^ @--upstream@: the host's upstream must be this repository.
    }
    deriving stock (Eq, Show)


-- | Which @release@ command, with what only it takes.
data ReleaseAction
    = -- | Create the release; the forge makes the tag at this branch.
      CreateAction BranchName
    | -- | Update the release: the branch at the new inputs commit, the
      -- local repository for the git checks, the release id expected.
      UpdateAction BranchName FilePath (Maybe ReleaseId)
    | -- | Read back only.
      VerifyAction
    deriving stock (Eq, Show)


-- | The options every @release@ command takes.
data ReleaseOptions = ReleaseOptions
    { tag :: Tag
    , title :: Text
    , bodyFile :: FilePath
    , zipFile :: FilePath
    , commit :: Sha
    , forkGuard :: Maybe RepoRef
    -- ^ @--fork@: the host's fork must be this repository.
    }
    deriving stock (Eq, Show)


-- | @pr open@'s options.
data PullOpenOptions = PullOpenOptions
    { headBranch :: BranchName
    -- ^ A branch of the host's fork.
    , commit :: Sha
    -- ^ The branch must be at this commit.
    , base :: BranchName
    -- ^ A branch of the host's upstream.
    , title :: Text
    , bodyFile :: FilePath
    , draft :: Bool
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | @pr ready@'s options.
data PullReadyOptions = PullReadyOptions
    { number :: ForgeNumber
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | @comment@'s options.
data CommentOptions = CommentOptions
    { number :: ForgeNumber
    , bodyFile :: FilePath
    , seenAfter :: Maybe UTCTime
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | @review request@'s options.
data ReviewRequestOptions = ReviewRequestOptions
    { number :: ForgeNumber
    , users :: NonEmpty Login
    , dismissedByPush :: Bool
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | @review dismiss@'s options.
data ReviewDismissOptions = ReviewDismissOptions
    { number :: ForgeNumber
    , review :: ReviewId
    , messageFile :: FilePath
    , dryRun :: Bool
    }
    deriving stock (Eq, Show)


-- | The outcome of parsing: run, or print help or the version and stop.
data Parsed
    = Run Invocation
    | ShowText String
    deriving stock (Eq, Show)


-- | Parse the arguments; 'Left' carries cmdargs' message for a usage error.
parseArgs :: [String] -> Either String Parsed
parseArgs argv = process argsMode argv >>= toParsed
  where
    toParsed parsed = case (cmdArgsHelp parsed, cmdArgsVersion parsed) of
        (Just help, _) -> Right $ ShowText help
        (_, Just v) -> Right $ ShowText v
        _ -> Run <$> toInvocation (cmdArgsValue parsed)


-- | cmdargs' view: one record per command.
data Args
    = DoctorArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , all_hosts :: Bool
        }
    | WatchArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , wait :: Maybe Int
        , watchlist :: Maybe FilePath
        , since :: Maybe String
        , numbers :: [String]
        }
    | ReviewPostArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , seen_after :: Maybe String
        , dry_run :: Bool
        , allow_term :: Maybe String
        , positional :: [String]
        }
    | FetchBaseArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , into_dir :: Maybe FilePath
        , only_kind :: Maybe String
        , upstream_guard :: Maybe String
        , positional :: [String]
        }
    | ReleaseArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , action :: String
        , release_tag :: Maybe String
        , release_title :: Maybe String
        , body_file :: Maybe FilePath
        , zip_file :: Maybe FilePath
        , commit_sha :: Maybe String
        , target_branch :: Maybe String
        , repo_dir :: Maybe FilePath
        , release_id :: Maybe Int
        , fork_guard :: Maybe String
        }
    | PullArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , action :: String
        , pr_head :: Maybe String
        , pr_base :: Maybe String
        , pr_title :: Maybe String
        , body_file :: Maybe FilePath
        , commit_sha :: Maybe String
        , pr_draft :: Bool
        , dry_run :: Bool
        , positional :: [String]
        }
    | CommentArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , body_file :: Maybe FilePath
        , seen_after :: Maybe String
        , dry_run :: Bool
        , positional :: [String]
        }
    | ReviewRequestArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , dismissed_by_push :: Bool
        , dry_run :: Bool
        , positional :: [String]
        }
    | ReviewDismissArgs
        { config :: Maybe FilePath
        , host :: Maybe String
        , verbose :: Bool
        , message_file :: Maybe FilePath
        , dry_run :: Bool
        , positional :: [String]
        }
    deriving stock (Data, Show)


-- | The checks cmdargs cannot express: options that exclude each other.
toInvocation :: Args -> Either String Invocation
toInvocation = \case
    DoctorArgs {config, host, verbose, all_hosts}
        | all_hosts && isJust host -> Left "doctor: give --host or --all-hosts, not both"
        | otherwise ->
            Right $
                common config host verbose $
                    Doctor $
                        if all_hosts then AllHosts else SelectedHost
    WatchArgs {config, host, verbose, wait, watchlist, since, numbers} -> do
        waitSeconds <- traverse positive wait
        sinceTime <- traverse (\t -> maybe (Left $ "watch: --since: not a time: " <> t) Right $ parseTime t) since
        extra <- traverse threadNumber numbers
        pure $ common config host verbose $ Watch WatchOptions {waitSeconds, watchlistFile = watchlist, sinceTime, extra}
    ReviewPostArgs {config, host, verbose, seen_after, dry_run, allow_term, positional} -> do
        (prText, eventText, headText, bodyFile, commentsFile) <- case positional of
            [a, b, c, d] -> Right (a, b, c, d, Nothing)
            [a, b, c, d, e] -> Right (a, b, c, d, Just e)
            _ -> Left reviewUsage
        number <- maybe (Left $ "review post: not a pull request number: " <> prText) (Right . ForgeNumber) $ readMaybe prText
        event <- case eventText of
            "APPROVE" -> Right Approve
            "REQUEST_CHANGES" -> Right RequestChanges
            "COMMENT" -> Right Comment
            other -> Left $ "review post: the event is APPROVE, REQUEST_CHANGES or COMMENT, not " <> other
        expectedHead <- either (Left . ("review post: " <>) . T.unpack) Right $ mkShaPrefix $ T.pack headText
        seenAfter <- traverse (\t -> maybe (Left $ "review post: --seen-after: not a time: " <> t) Right $ parseTime t) seen_after
        pure $
            common config host verbose $
                ReviewPost
                    ReviewPostOptions
                        { number
                        , event
                        , expectedHead
                        , bodyFile
                        , commentsFile
                        , seenAfter
                        , dryRun = dry_run
                        , allow = T.pack <$> allow_term
                        }
    FetchBaseArgs {config, host, verbose, into_dir, only_kind, upstream_guard, positional} -> do
        tagText <- case positional of
            [t] -> Right t
            _ -> Left fetchUsage
        into <- maybe (Left $ "fetch-base: give --into DIR; " <> fetchUsage) Right into_dir
        kinds <- case only_kind of
            Nothing -> Right $ FullZip :| [UpdateZip]
            Just "full" -> Right $ FullZip :| []
            Just "update" -> Right $ UpdateZip :| []
            Just other -> Left $ "fetch-base: --only is full or update, not " <> other
        upstreamGuard <- traverse (repoArg "fetch-base: --upstream") upstream_guard
        pure $ common config host verbose $ FetchBase FetchBaseOptions {tag = Tag $ T.pack tagText, into, kinds, upstreamGuard}
    ReleaseArgs {config, host, verbose, action, release_tag, release_title, body_file, zip_file, commit_sha, target_branch, repo_dir, release_id, fork_guard} -> do
        let need flag = maybe (Left $ "release " <> action <> ": give " <> flag) Right
        tagText <- need "--tag" release_tag
        title <- need "--title" release_title
        bodyFile <- need "--body" body_file
        zipFile <- need "--zip" zip_file
        commitText <- need "--commit" commit_sha
        commit <- either (Left . (("release " <> action <> ": --commit: ") <>) . T.unpack) Right $ mkSha $ T.pack commitText
        forkGuard <- traverse (repoArg $ "release " <> action <> ": --fork") fork_guard
        let only flags = case [f | (f, True) <- flags] of
                [] -> Right ()
                extra -> Left $ "release " <> action <> ": " <> unwords extra <> " is not for " <> action
            branchOf = BranchName . T.pack
        releaseAction <- case action of
            "create" -> do
                only [("--repo", isJust repo_dir), ("--release-id", isJust release_id)]
                CreateAction . branchOf <$> need "--target" target_branch
            "update" -> do
                branch <- branchOf <$> need "--target" target_branch
                repo <- need "--repo" repo_dir
                rid <- traverse (\n -> if n > 0 then Right $ ReleaseId $ fromIntegral n else Left "release update: --release-id: a positive number") release_id
                pure $ UpdateAction branch repo rid
            "verify" -> do
                only [("--target", isJust target_branch), ("--repo", isJust repo_dir), ("--release-id", isJust release_id)]
                pure VerifyAction
            other -> Left $ "release: create, update or verify, not " <> other
        pure $
            common config host verbose $
                Release
                    releaseAction
                    ReleaseOptions {tag = Tag $ T.pack tagText, title = T.pack title, bodyFile, zipFile, commit, forkGuard}
    PullArgs {config, host, verbose, action, pr_head, pr_base, pr_title, body_file, commit_sha, pr_draft, dry_run, positional} -> do
        let prefix = "pr " <> action <> ": "
            need flag = maybe (Left $ prefix <> "give " <> flag) Right
            only flags = case [f | (f, True) <- flags] of
                [] -> Right ()
                extra -> Left $ prefix <> unwords extra <> " is not for " <> action
        command <- case action of
            "open" -> do
                only [("PR", not $ null positional)]
                headText <- need "--head" pr_head
                baseText <- need "--base" pr_base
                title <- T.pack <$> need "--title" pr_title
                bodyFile <- need "--body" body_file
                commitText <- need "--commit" commit_sha
                commit <- either (Left . ((prefix <> "--commit: ") <>) . T.unpack) Right $ mkSha $ T.pack commitText
                pure $
                    PullOpen
                        PullOpenOptions
                            { headBranch = BranchName $ T.pack headText
                            , commit
                            , base = BranchName $ T.pack baseText
                            , title
                            , bodyFile
                            , draft = pr_draft
                            , dryRun = dry_run
                            }
            "ready" -> do
                only
                    [ ("--head", isJust pr_head)
                    , ("--base", isJust pr_base)
                    , ("--title", isJust pr_title)
                    , ("--body", isJust body_file)
                    , ("--commit", isJust commit_sha)
                    , ("--draft", pr_draft)
                    ]
                number <- case positional of
                    [n] -> pullNumber prefix n
                    _ -> Left "usage: larp-tools pr ready [--dry-run] PR"
                pure $ PullReady PullReadyOptions {number, dryRun = dry_run}
            other -> Left $ "pr: open or ready, not " <> other
        pure $ common config host verbose command
    CommentArgs {config, host, verbose, body_file, seen_after, dry_run, positional} -> do
        let usage = "usage: larp-tools comment --body FILE [--seen-after TIME] [--dry-run] N"
        number <- case positional of
            [n] -> pullNumber "comment: " n
            _ -> Left usage
        bodyFile <- maybe (Left $ "comment: give --body FILE; " <> usage) Right body_file
        seenAfter <- traverse (\t -> maybe (Left $ "comment: --seen-after: not a time: " <> t) Right $ parseTime t) seen_after
        pure $ common config host verbose $ CommentPost CommentOptions {number, bodyFile, seenAfter, dryRun = dry_run}
    ReviewRequestArgs {config, host, verbose, dismissed_by_push, dry_run, positional} -> do
        (n, names) <- case positional of
            n : first : rest -> Right (n, first :| rest)
            _ -> Left "usage: larp-tools review request [--dismissed-by-push] [--dry-run] PR USER..."
        number <- pullNumber "review request: " n
        pure $
            common config host verbose $
                ReviewRequest
                    ReviewRequestOptions
                        { number
                        , users = Login . T.pack <$> names
                        , dismissedByPush = dismissed_by_push
                        , dryRun = dry_run
                        }
    ReviewDismissArgs {config, host, verbose, message_file, dry_run, positional} -> do
        let usage = "usage: larp-tools review dismiss --message FILE [--dry-run] PR REVIEW-ID"
        (number, review) <- case positional of
            [n, r] -> do
                number <- pullNumber "review dismiss: " n
                rid <- maybe (Left $ "review dismiss: not a review id: " <> r) Right $ readMaybe r
                pure (number, ReviewId rid)
            _ -> Left usage
        messageFile <- maybe (Left $ "review dismiss: give --message FILE; " <> usage) Right message_file
        pure $ common config host verbose $ ReviewDismiss ReviewDismissOptions {number, review, messageFile, dryRun = dry_run}
  where
    pullNumber prefix raw = maybe (Left $ prefix <> "not a number: " <> raw) (Right . ForgeNumber) $ readMaybe raw
    fetchUsage = "usage: larp-tools fetch-base --into DIR [--only full|update] [--upstream OWNER/NAME] TAG"
    repoArg what raw = either (Left . ((what <> ": ") <>) . T.unpack) Right $ parseRepoRef $ T.pack raw
    reviewUsage =
        "usage: larp-tools review post [--seen-after TIME] [--dry-run] [--allow TERM]"
            <> " PR APPROVE|REQUEST_CHANGES|COMMENT HEAD-PREFIX BODY-FILE [COMMENTS-FILE]"
    positive n
        | n > 0 = Right $ fromIntegral n
        | otherwise = Left $ "watch: --wait: give a number of seconds above 0, not " <> show n
    threadNumber raw = maybe (Left $ "watch: not a thread number: " <> raw) (Right . ForgeNumber) $ readMaybe raw


-- | An ISO 8601 time with a zone (@2026-12-08T10:05:00Z@ or
-- @2026-12-08T11:05:00+01:00@), as UTC.
parseTime :: String -> Maybe UTCTime
parseTime raw = iso8601ParseM raw <|> (zonedTimeToUTC <$> iso8601ParseM raw)


-- | The options every command shares, around its command.
common :: Maybe FilePath -> Maybe String -> Bool -> Command -> Invocation
common config host verbose command =
    Invocation
        { configFile = config
        , selectedHost = HostId . T.pack <$> host
        , verbosity = if verbose then Verbose else Quiet
        , command
        }


-- | @larp-tools COMMAND ...@. cmdargs treats a one-element 'modes_' as a
-- program without commands, so the commands, each built from its
-- annotation, sit under an explicit parent mode that has only help and
-- version flags and refuses to run without a command.
argsMode :: Mode (CmdArgs Args)
argsMode = parent
  where
    parent =
        doctorMode
            { modeNames = ["larp-tools"]
            , modeHelp = "A Forgejo client for working on larp."
            , modeHelpSuffix = []
            , modeGroupModes = toGroup [doctorMode, watchMode, reviewMode, pullMode, commentMode, fetchBaseMode, releaseMode]
            , modeGroupFlags =
                toGroup
                    [ flagHelpSimple $ \v -> v {cmdArgsHelp = Just $ show $ helpText [] HelpFormatDefault parent}
                    , flagVersion $ \v -> v {cmdArgsVersion = Just $ "larp-tools " <> showVersion version <> "\n"}
                    ]
            , modeArgs = ([], Nothing)
            , modeCheck = \v ->
                if isJust (cmdArgsHelp v) || isJust (cmdArgsVersion v)
                    then Right v
                    else Left "give a command (doctor, watch, review, pr, comment, fetch-base, release); --help lists them"
            }
    -- @release@ is a group of three commands with the same flags.
    releaseMode =
        (releaseSub "create")
            { modeNames = ["release"]
            , modeHelp = "Our release on the fork: create, update, verify"
            , modeGroupModes = toGroup $ map releaseSub ["create", "update", "verify"]
            , modeGroupFlags = toGroup []
            , modeArgs = ([], Nothing)
            , modeCheck = const $ Left "give a release command (create, update, verify)"
            }
    releaseSub name = (commandMode $ releaseAnnotation name) {modeNames = [name]}
    fetchBaseMode = (commandMode fetchBaseAnnotation) {modeNames = ["fetch-base"]}
    -- @review@ is a group: post, request, dismiss.
    reviewMode =
        postMode
            { modeNames = ["review"]
            , modeHelp = "Reviews: post, request, dismiss"
            , modeGroupModes = toGroup [postMode, requestMode, dismissMode]
            , modeGroupFlags = toGroup []
            , modeArgs = ([], Nothing)
            , modeCheck = const $ Left "give a review command (post, request, dismiss)"
            }
    postMode = (commandMode reviewPostAnnotation) {modeNames = ["post"]}
    requestMode = (commandMode reviewRequestAnnotation) {modeNames = ["request"]}
    dismissMode = (commandMode reviewDismissAnnotation) {modeNames = ["dismiss"]}
    -- @pr@ is a group of two commands with the same flags.
    pullMode =
        (pullSub "open")
            { modeNames = ["pr"]
            , modeHelp = "Our pull requests: open, ready"
            , modeGroupModes = toGroup $ map pullSub ["open", "ready"]
            , modeGroupFlags = toGroup []
            , modeArgs = ([], Nothing)
            , modeCheck = const $ Left "give a pr command (open, ready)"
            }
    pullSub name = (commandMode $ pullAnnotation name) {modeNames = [name]}
    commentMode = (commandMode commentAnnotation) {modeNames = ["comment"]}
    doctorMode = (commandMode doctorAnnotation) {modeNames = ["doctor"]}
    watchMode = (commandMode watchAnnotation) {modeNames = ["watch"]}


-- | A command's mode, from its annotation.
commandMode :: Annotate Ann -> Mode (CmdArgs Args)
commandMode = cmdArgsMode_


doctorAnnotation :: Annotate Ann
doctorAnnotation =
    record
        DoctorArgs {config = Nothing, host = Nothing, verbose = False, all_hosts = False}
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , all_hosts := False += CmdArgs.help "Check every configured host, not only one"
        ]
        += CmdArgs.help "Check the config, the token, git and the API; report a Cloudflare challenge"
        += CmdArgs.program "larp-tools doctor"
        += CmdArgs.summary ("larp-tools " <> showVersion version)


watchAnnotation :: Annotate Ann
watchAnnotation =
    record
        WatchArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , wait = Nothing
            , watchlist = Nothing
            , since = Nothing
            , numbers = []
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , wait := Nothing
            += CmdArgs.help "Check every SECS seconds until there is news, then print it and exit"
            += CmdArgs.typ "SECS"
        , watchlist := Nothing
            += CmdArgs.help "Others' threads to follow: a number first on each line, then a note"
            += CmdArgs.typFile
        , since := Nothing
            += CmdArgs.help "Look back to this ISO 8601 time instead of the last check"
            += CmdArgs.typ "TIME"
        , numbers := [] += CmdArgs.args += CmdArgs.typ "N"
        ]
        += CmdArgs.help
            "Print what is new on our pull requests, the watchlist's threads and N...: comments, reviews, pushes, state changes, a head past our review, conflicts"
        += CmdArgs.program "larp-tools watch"


reviewPostAnnotation :: Annotate Ann
reviewPostAnnotation =
    record
        ReviewPostArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , seen_after = Nothing
            , dry_run = False
            , allow_term = Nothing
            , positional = []
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , seen_after := Nothing
            += CmdArgs.help "Others' comments and reviews up to this ISO 8601 time have been read"
            += CmdArgs.typ "TIME"
        , dry_run := False += CmdArgs.help "Run every check, then print what would be sent instead of sending"
        , allow_term := Nothing
            += CmdArgs.name "allow"
            += CmdArgs.explicit
            += CmdArgs.help "Let one configured privacy term through, spelled as in the config"
            += CmdArgs.typ "TERM"
        , positional := [] += CmdArgs.args += CmdArgs.typ "PR EVENT HEAD BODY [COMMENTS]"
        ]
        += CmdArgs.help
            "Post a review on upstream: check the pull request, the comments' lines, newer activity and privacy, post it pending, read it back, submit, read back. EVENT is APPROVE, REQUEST_CHANGES or COMMENT; HEAD is the head's first 7+ hex digits; COMMENTS is a JSON array of {path, line, side, body[, start_line]}. Exits: 2 usage, 3 closed, locked or moved, 4 privacy, 5 read-back, 6 not in the diff, 7 newer activity"
        += CmdArgs.program "larp-tools review post"


fetchBaseAnnotation :: Annotate Ann
fetchBaseAnnotation =
    record
        FetchBaseArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , into_dir = Nothing
            , only_kind = Nothing
            , upstream_guard = Nothing
            , positional = []
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , into_dir := Nothing
            += CmdArgs.name "into"
            += CmdArgs.explicit
            += CmdArgs.help "An existing folder; each zip lands here under its own name"
            += CmdArgs.typDir
        , only_kind := Nothing
            += CmdArgs.name "only"
            += CmdArgs.explicit
            += CmdArgs.help "Fetch only the full or the update zip"
            += CmdArgs.typ "full|update"
        , upstream_guard := Nothing
            += CmdArgs.name "upstream"
            += CmdArgs.explicit
            += CmdArgs.help "Refuse unless the host's upstream is this repository"
            += CmdArgs.typ "OWNER/NAME"
        , positional := [] += CmdArgs.args += CmdArgs.typ "TAG"
        ]
        += CmdArgs.help
            "Download upstream's official Linux FULL and UPDATE zips of release TAG from the host, without the token, and keep each only if its checksums (the release's SHA256SUMS.txt, the notes' NAME  HEX lines) name it, agree and match. Prints one line per zip: KIND PATH SHA256 SOURCES. Exits: 1 a forge, download or disk failure, 2 usage or the folder, 3 the release lacks a zip or a checksum, 4 a checksum refused a zip"
        += CmdArgs.program "larp-tools fetch-base"


releaseAnnotation :: String -> Annotate Ann
releaseAnnotation name =
    record
        ReleaseArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , action = name
            , release_tag = Nothing
            , release_title = Nothing
            , body_file = Nothing
            , zip_file = Nothing
            , commit_sha = Nothing
            , target_branch = Nothing
            , repo_dir = Nothing
            , release_id = Nothing
            , fork_guard = Nothing
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , action := name += CmdArgs.ignore
        , release_tag := Nothing += CmdArgs.name "tag" += CmdArgs.explicit += CmdArgs.help "The release's tag" += CmdArgs.typ "TAG"
        , release_title := Nothing += CmdArgs.name "title" += CmdArgs.explicit += CmdArgs.help "The release's title" += CmdArgs.typ "TEXT"
        , body_file := Nothing += CmdArgs.name "body" += CmdArgs.explicit += CmdArgs.help "The release's notes (UTF-8)" += CmdArgs.typFile
        , zip_file := Nothing += CmdArgs.name "zip" += CmdArgs.explicit += CmdArgs.help "The release's one asset, uploaded under its file name" += CmdArgs.typFile
        , commit_sha := Nothing
            += CmdArgs.name "commit"
            += CmdArgs.explicit
            += CmdArgs.help "create: the inputs commit (branch and new tag); update: the new inputs commit (branch); verify: the tag's commit"
            += CmdArgs.typ "SHA"
        , target_branch := Nothing += CmdArgs.name "target" += CmdArgs.explicit += CmdArgs.help "create, update: the snapshot branch" += CmdArgs.typ "BRANCH"
        , repo_dir := Nothing += CmdArgs.name "repo" += CmdArgs.explicit += CmdArgs.help "update: a local repository holding both commits" += CmdArgs.typDir
        , release_id := Nothing += CmdArgs.name "release-id" += CmdArgs.explicit += CmdArgs.help "update: the release must still be this one" += CmdArgs.typ "N"
        , fork_guard := Nothing
            += CmdArgs.name "fork"
            += CmdArgs.explicit
            += CmdArgs.help "Refuse unless the host's fork is this repository"
            += CmdArgs.typ "OWNER/NAME"
        ]
        += CmdArgs.help (releaseHelp name)
        += CmdArgs.program ("larp-tools release " <> name)
  where
    releaseHelp = \case
        "create" ->
            "Create our release on the fork: no release or tag of TAG yet, the branch at the commit; create it (published, not a pre-release), upload the zip, read back. Exits: 1 a read failed (nothing written), 2 usage, 3 refused (nothing written), 5 written but not as planned (fix by hand)"
        "update" ->
            "Update our release of TAG: the tag's commit an ancestor of the new commit, play's tree unchanged outside the inputs folder, the branch at the new commit; upload the new zip, delete the other assets, replace title and body, read back. Exits as create"
        _ ->
            "Read our release of TAG back and compare it with the title, notes, zip and the tag's commit. Exits: 0 as expected, 1 different or unreadable, 2 usage"


pullAnnotation :: String -> Annotate Ann
pullAnnotation name =
    record
        PullArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , action = name
            , pr_head = Nothing
            , pr_base = Nothing
            , pr_title = Nothing
            , body_file = Nothing
            , commit_sha = Nothing
            , pr_draft = False
            , dry_run = False
            , positional = []
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , action := name += CmdArgs.ignore
        , pr_head := Nothing += CmdArgs.name "head" += CmdArgs.explicit += CmdArgs.help "open: a branch of the host's fork" += CmdArgs.typ "BRANCH"
        , pr_base := Nothing += CmdArgs.name "base" += CmdArgs.explicit += CmdArgs.help "open: a branch of the host's upstream" += CmdArgs.typ "BRANCH"
        , pr_title := Nothing
            += CmdArgs.name "title"
            += CmdArgs.explicit
            += CmdArgs.help "open: the title, without a draft prefix"
            += CmdArgs.typ "TEXT"
        , body_file := Nothing
            += CmdArgs.name "body"
            += CmdArgs.explicit
            += CmdArgs.help "open: the description (UTF-8, one line per paragraph)"
            += CmdArgs.typFile
        , commit_sha := Nothing += CmdArgs.name "commit" += CmdArgs.explicit += CmdArgs.help "open: the branch must be at this commit" += CmdArgs.typ "SHA"
        , pr_draft := False += CmdArgs.name "draft" += CmdArgs.explicit += CmdArgs.help "open: as a draft (the title gets \"WIP: \" before it)"
        , dry_run := False += CmdArgs.help "Run every check, then print what would be sent instead of sending"
        , positional := [] += CmdArgs.args += CmdArgs.typ (if name == "ready" then "PR" else "")
        ]
        += CmdArgs.help (pullHelp name)
        += CmdArgs.program ("larp-tools pr " <> name)
  where
    pullHelp = \case
        "open" ->
            "Open a pull request from a branch of the host's fork into its upstream: title and body pass the privacy scan and have one line per paragraph, the branch is at the commit, the base exists, no open pull request comes from the branch; open it (a draft with --draft), read back. Prints PR #N draft|ready SHA BASE URL. Exits: 1 a read failed (nothing written), 2 usage or a bad title or body, 3 refused (nothing written; a 403 is not permitted for this account), 4 privacy, 5 written but not as planned (fix by hand)"
        _ ->
            "Turn a draft of ours into a ready pull request: open, ours, a draft by a WIP: or [WIP] prefix; send the title without it, read back. Exits as open"


commentAnnotation :: Annotate Ann
commentAnnotation =
    record
        CommentArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , body_file = Nothing
            , seen_after = Nothing
            , dry_run = False
            , positional = []
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , body_file := Nothing
            += CmdArgs.name "body"
            += CmdArgs.explicit
            += CmdArgs.help "The comment (UTF-8, one line per paragraph); others' activity after its mtime must have been read"
            += CmdArgs.typFile
        , seen_after := Nothing
            += CmdArgs.help "Others' comments and reviews up to this ISO 8601 time have been read"
            += CmdArgs.typ "TIME"
        , dry_run := False += CmdArgs.help "Run every check, then print what would be sent instead of sending"
        , positional := [] += CmdArgs.args += CmdArgs.typ "N"
        ]
        += CmdArgs.help
            "Comment on issue or pull request N on the host's upstream: privacy scan, one line per paragraph, the thread not locked, no newer activity; post, read back. Prints COMMENT ID URL. Exits: 1 the thread could not be read, 2 usage or a wrapped body, 3 locked or refused (nothing posted; a 403 is not permitted for this account), 4 privacy, 5 posted but not as written (fix by hand), 7 newer activity"
        += CmdArgs.program "larp-tools comment"


reviewRequestAnnotation :: Annotate Ann
reviewRequestAnnotation =
    record
        ReviewRequestArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , dismissed_by_push = False
            , dry_run = False
            , positional = []
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , dismissed_by_push := False
            += CmdArgs.help "Re-ask reviewers our push dismissed: each one's latest approval or change request must be stale or dismissed"
        , dry_run := False += CmdArgs.help "Run every check, then print what would be sent instead of sending"
        , positional := [] += CmdArgs.args += CmdArgs.typ "PR USER..."
        ]
        += CmdArgs.help
            "Ask users to review pull request PR on the host's upstream; never one whose approval stands (asking again would void it). Read back. Prints REQUESTED USER... URL. Exits: 1 a read failed, 2 usage, 3 refused (nothing sent; a 403 is not permitted for this account), 5 sent but not as asked (check by hand)"
        += CmdArgs.program "larp-tools review request"


reviewDismissAnnotation :: Annotate Ann
reviewDismissAnnotation =
    record
        ReviewDismissArgs
            { config = Nothing
            , host = Nothing
            , verbose = False
            , message_file = Nothing
            , dry_run = False
            , positional = []
            }
        [ config := Nothing += configHelp += CmdArgs.typFile
        , host := Nothing += hostHelp += CmdArgs.typ "ID"
        , verbose := False += verboseHelp
        , message_file := Nothing
            += CmdArgs.name "message"
            += CmdArgs.explicit
            += CmdArgs.help "Why: what the reviewer misread and the evidence (UTF-8, one line per paragraph)"
            += CmdArgs.typFile
        , dry_run := False += CmdArgs.help "Run every check, then print what would be sent instead of sending"
        , positional := [] += CmdArgs.args += CmdArgs.typ "PR REVIEW-ID"
        ]
        += CmdArgs.help
            "Dismiss an approval or change request on one of our open pull requests on the host's upstream, with a message; read back. Prints DISMISSED ID URL. Exits: 1 a read failed, 2 usage or a bad message, 3 refused (nothing sent; a 403 is not permitted for this account), 4 privacy, 5 sent but not dismissed (check by hand)"
        += CmdArgs.program "larp-tools review dismiss"


-- | The shared options' help.
configHelp, hostHelp, verboseHelp :: Ann
configHelp = CmdArgs.help "Config file (default: $XDG_CONFIG_HOME/larp-tools/config.toml)"
hostHelp = CmdArgs.help "The configured host to use (default: the config's default-host)"
verboseHelp = CmdArgs.help "Log each request to stderr"
