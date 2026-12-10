{- | The command line, parsed purely with cmdargs' Explicit interface into
an 'Invocation'. Each command is defined once, beside its mode: its flags
and arguments parse into their types as they are read, and its required
values are checked in one place when the line ends, giving the typed
'Command'.
-}
module LarpTools.Cli
    ( parseArgs
    , parseTime
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import Numeric.Natural (Natural)
import System.Console.CmdArgs.Explicit (Flag, Help, Name, flagBool)

import LarpTools.Cli.Internal.Node (Node (..), Spec (..), group, leaf, onPart)
import LarpTools.Cli.Internal.Value
    ( assetKind
    , branch
    , coreChoice
    , dryRunFlag
    , filePath
    , forgeNumber
    , need
    , nonEmptyText
    , parseTime
    , positional
    , positiveNumber
    , programHash
    , publishStep
    , repoRef
    , reviewEvent
    , seconds
    , seenAfterFlag
    , settingsSpec
    , sha
    , shaPrefix
    , stamp
    , time
    , valued
    )
import LarpTools.Cli.Types
    ( Command (..)
    , CommentOptions (..)
    , Common (..)
    , DoctorScope (..)
    , FetchBaseOptions (..)
    , LogRemovalOptions (..)
    , MutateOptions (..)
    , Parsed (..)
    , PublishOptions (..)
    , PullOpenOptions (..)
    , PullReadyOptions (..)
    , ReleaseAction (..)
    , ReleaseOptions (..)
    , ReviewDismissOptions (..)
    , ReviewPostOptions (..)
    , ReviewRequestOptions (..)
    , ShaderInfoOptions (..)
    , WatchOptions (..)
    )
import LarpTools.Cpu.CoreChoice (CoreChoice)
import LarpTools.Forge.Release (ReleaseId (..))
import LarpTools.Forge.Review (ReviewEvent, ReviewId (..))
import LarpTools.Forge.Types (BranchName (..), ForgeNumber, Login (..), RepoRef, Sha, ShaPrefix, Tag (..))
import LarpTools.Publish.PlayList (Stamp)
import LarpTools.Publish.Step (Step)
import LarpTools.Release.AssetKind (AssetKind (..))
import LarpTools.Shader.ProgramHash (ProgramHash)
import LarpTools.Shader.Selection (Selection (..))
import LarpTools.Shader.Settings (SettingsSpec, noOverrides)


-- | Parse the arguments; 'Left' carries the message for a usage error,
-- which names the command and the flag or argument at fault.
parseArgs :: [String] -> Either String Parsed
parseArgs = program.parse []


-- | @larp-tools COMMAND ...@: every command, in the order help lists them.
program :: Node
program =
    group
        "larp-tools"
        "A Forgejo client for working on larp."
        "give a command (doctor, watch, review, pr, comment, fetch-base, release, publish, log, shader, mutate); --help lists them"
        [ doctor
        , watch
        , group
            "review"
            "Reviews: post, request, dismiss"
            "give a review command (post, request, dismiss)"
            [reviewPost, reviewRequest, reviewDismiss]
        , group "pr" "Our pull requests: open, ready" "give a pr command (open, ready)" [pullOpen, pullReady]
        , comment
        , fetchBase
        , group
            "release"
            "Our release on the fork: create, update, verify"
            "give a release command (create, update, verify)"
            [release "create" createHelp createFlags createAction, release "update" updateHelp updateFlags updateAction, release "verify" verifyHelp ([], ()) verifyAction]
        , publish
        , group "log" "Read larp's play.log: removal" "give a log command (removal)" [logRemoval]
        , group "shader" "The title's shader programs as a larp revision translates them: info" "give a shader command (info)" [shaderInfo]
        , mutateCommand
        ]


------------------------------------------------------------------------
-- The commands

doctor :: Node
doctor =
    leaf
        Spec
            { name = "doctor"
            , help = "Check the config, the token, git and the API; report a Cloudflare challenge"
            , start = SelectedHost
            , flags = [flagBool ["all-hosts", "a"] (\on _ -> if on then AllHosts else SelectedHost) "Check every configured host, not only one"]
            , args = ([], Nothing)
            , finish = \shared scope -> case (scope, shared.selectedHost) of
                (AllHosts, Just _) -> Left "give --host or --all-hosts, not both"
                _ -> Right $ Doctor scope
            }


watch :: Node
watch =
    leaf
        Spec
            { name = "watch"
            , help = "Print what is new on our pull requests, the watchlist's threads and N...: comments, reviews, pushes, state changes, a head past our review, conflicts"
            , start = WatchOptions {waitSeconds = Nothing, watchlistFile = Nothing, sinceTime = Nothing, extra = []}
            , flags =
                [ valued ["wait"] "SECS" "Check every SECS seconds until there is news, then print it and exit" seconds $
                    \v o -> o {waitSeconds = Just v}
                , valued ["watchlist"] "FILE" "Others' threads to follow: a number first on each line, then a note" filePath $
                    \v o -> o {watchlistFile = Just v}
                , valued ["since", "s"] "TIME" "Look back to this ISO 8601 time instead of the last check" time $
                    \v o -> o {sinceTime = Just v}
                ]
            , args = ([], Just $ positional "[N]" "a thread number above 0" forgeNumber $ \v o -> o {extra = o.extra <> [v]})
            , finish = \_ -> Right . Watch
            }


-- | @review post@ on its way: post-review.sh's arguments arrive in order.
data PostDraft = PostDraft
    { postNumber :: Maybe ForgeNumber
    , postEvent :: Maybe ReviewEvent
    , postHead :: Maybe ShaPrefix
    , postBody :: Maybe FilePath
    , postComments :: Maybe FilePath
    , postSeenAfter :: Maybe UTCTime
    , postDryRun :: Bool
    , postAllow :: Maybe Text
    }


reviewPost :: Node
reviewPost =
    leaf
        Spec
            { name = "post"
            , help = "Post a review on upstream: check the pull request, the comments' lines, newer activity and privacy, post it pending, read it back, submit, read back. EVENT is APPROVE, REQUEST_CHANGES or COMMENT; HEAD is the head's first 7+ hex digits; COMMENTS is a JSON array of {path, line, side, body[, start_line]}. Exits: 2 usage, 3 closed, locked or moved, 4 privacy, 5 read-back, 6 not in the diff, 7 newer activity"
            , start = PostDraft Nothing Nothing Nothing Nothing Nothing Nothing False Nothing
            , flags =
                [ seenAfterFlag $ \v d -> d {postSeenAfter = Just v}
                , dryRunFlag ["d"] $ \v d -> d {postDryRun = v}
                , valued ["allow"] "TERM" "Let one configured privacy term through, spelled as in the config" nonEmptyText $
                    \v d -> d {postAllow = Just v}
                ]
            , args =
                (
                    [ positional "PR" "a pull request number above 0" forgeNumber $ \v d -> d {postNumber = Just v}
                    , positional "EVENT" "APPROVE, REQUEST_CHANGES or COMMENT" reviewEvent $ \v d -> d {postEvent = Just v}
                    , positional "HEAD" "the head's first 7 to 64 lowercase hex digits" shaPrefix $ \v d -> d {postHead = Just v}
                    , positional "BODY" "a file" filePath $ \v d -> d {postBody = Just v}
                    , positional "[COMMENTS]" "a file" filePath $ \v d -> d {postComments = Just v}
                    ]
                , Nothing
                )
            , finish = \_ d -> do
                let usage =
                        "usage: larp-tools review post [--seen-after TIME] [--dry-run] [--allow TERM]"
                            <> " PR APPROVE|REQUEST_CHANGES|COMMENT HEAD-PREFIX BODY-FILE [COMMENTS-FILE]"
                number <- need usage d.postNumber
                event <- need usage d.postEvent
                expectedHead <- need usage d.postHead
                bodyFile <- need usage d.postBody
                pure $
                    ReviewPost
                        ReviewPostOptions
                            { number
                            , event
                            , expectedHead
                            , bodyFile
                            , commentsFile = d.postComments
                            , seenAfter = d.postSeenAfter
                            , dryRun = d.postDryRun
                            , allow = d.postAllow
                            }
            }


-- | @review request@ on its way.
data RequestDraft = RequestDraft
    { requestNumber :: Maybe ForgeNumber
    , requestUsers :: [Login]
    , requestByPush :: Bool
    , requestDryRun :: Bool
    }


reviewRequest :: Node
reviewRequest =
    leaf
        Spec
            { name = "request"
            , help = "Ask users to review pull request PR on the host's upstream; never one whose approval stands (asking again would void it). Read back. Prints REQUESTED USER... URL. Exits: 1 a read failed, 2 usage, 3 refused (nothing sent; a 403 is not permitted for this account), 5 sent but not as asked (check by hand)"
            , start = RequestDraft Nothing [] False False
            , flags =
                [ flagBool
                    ["dismissed-by-push"]
                    (\v d -> d {requestByPush = v})
                    "Re-ask reviewers our push dismissed: each one's latest approval or change request must be stale or dismissed"
                , dryRunFlag [] $ \v d -> d {requestDryRun = v}
                ]
            , args =
                ( [positional "PR" "a pull request number above 0" forgeNumber $ \v d -> d {requestNumber = Just v}]
                , Just $ positional "USER..." "a login" (fmap Login . nonEmptyText) $ \v d -> d {requestUsers = d.requestUsers <> [v]}
                )
            , finish = \_ d -> do
                let usage = "usage: larp-tools review request [--dismissed-by-push] [--dry-run] PR USER..."
                number <- need usage d.requestNumber
                users <- case d.requestUsers of
                    u : us -> Right $ u :| us
                    [] -> Left usage
                pure $ ReviewRequest ReviewRequestOptions {number, users, dismissedByPush = d.requestByPush, dryRun = d.requestDryRun}
            }


-- | @review dismiss@ on its way.
data DismissDraft = DismissDraft
    { dismissNumber :: Maybe ForgeNumber
    , dismissReview :: Maybe ReviewId
    , dismissMessage :: Maybe FilePath
    , dismissDryRun :: Bool
    }


reviewDismiss :: Node
reviewDismiss =
    leaf
        Spec
            { name = "dismiss"
            , help = "Dismiss an approval or change request on one of our open pull requests on the host's upstream, with a message; read back. Prints DISMISSED ID URL. Exits: 1 a read failed, 2 usage or a bad message, 3 refused (nothing sent; a 403 is not permitted for this account), 4 privacy, 5 sent but not dismissed (check by hand)"
            , start = DismissDraft Nothing Nothing Nothing False
            , flags =
                [ valued ["message"] "FILE" "Why: what the reviewer misread and the evidence (UTF-8, one line per paragraph)" filePath $
                    \v d -> d {dismissMessage = Just v}
                , dryRunFlag ["d"] $ \v d -> d {dismissDryRun = v}
                ]
            , args =
                (
                    [ positional "PR" "a pull request number above 0" forgeNumber $ \v d -> d {dismissNumber = Just v}
                    , positional "REVIEW-ID" "a review id above 0" (fmap ReviewId . positiveNumber) $ \v d -> d {dismissReview = Just v}
                    ]
                , Nothing
                )
            , finish = \_ d -> do
                let usage = "usage: larp-tools review dismiss --message FILE [--dry-run] PR REVIEW-ID"
                number <- need usage d.dismissNumber
                review <- need usage d.dismissReview
                messageFile <- need ("give --message FILE; " <> usage) d.dismissMessage
                pure $ ReviewDismiss ReviewDismissOptions {number, review, messageFile, dryRun = d.dismissDryRun}
            }


-- | @pr open@ on its way.
data OpenDraft = OpenDraft
    { openHead :: Maybe BranchName
    , openBase :: Maybe BranchName
    , openTitle :: Maybe Text
    , openBody :: Maybe FilePath
    , openCommit :: Maybe Sha
    , openDraft :: Bool
    , openDryRun :: Bool
    }


pullOpen :: Node
pullOpen =
    leaf
        Spec
            { name = "open"
            , help = "Open a pull request from a branch of the host's fork into its upstream: title and body pass the privacy scan and have one line per paragraph, the branch is at the commit, the base exists, no open pull request comes from the branch; open it (a draft with --draft), read back. Prints PR #N draft|ready SHA BASE URL. Exits: 1 a read failed (nothing written), 2 usage or a bad title or body, 3 refused (nothing written; a 403 is not permitted for this account), 4 privacy, 5 written but not as planned (fix by hand)"
            , start = OpenDraft Nothing Nothing Nothing Nothing Nothing False False
            , flags =
                [ valued ["head"] "BRANCH" "open: a branch of the host's fork" branch $ \v d -> d {openHead = Just v}
                , valued ["base"] "BRANCH" "open: a branch of the host's upstream" branch $ \v d -> d {openBase = Just v}
                , valued ["title"] "TEXT" "open: the title, without a draft prefix" nonEmptyText $ \v d -> d {openTitle = Just v}
                , valued ["body"] "FILE" "open: the description (UTF-8, one line per paragraph)" filePath $ \v d -> d {openBody = Just v}
                , valued ["commit"] "SHA" "open: the branch must be at this commit" sha $ \v d -> d {openCommit = Just v}
                , flagBool ["draft"] (\v d -> d {openDraft = v}) "open: as a draft (the title gets \"WIP: \" before it)"
                , dryRunFlag ["d"] $ \v d -> d {openDryRun = v}
                ]
            , args = ([], Nothing)
            , finish = \_ d -> do
                headBranch <- need "give --head" d.openHead
                base <- need "give --base" d.openBase
                title <- need "give --title" d.openTitle
                bodyFile <- need "give --body" d.openBody
                commit <- need "give --commit" d.openCommit
                pure $ PullOpen PullOpenOptions {headBranch, commit, base, title, bodyFile, draft = d.openDraft, dryRun = d.openDryRun}
            }


-- | @pr ready@ on its way.
data ReadyDraft = ReadyDraft
    { readyNumber :: Maybe ForgeNumber
    , readyDryRun :: Bool
    }


pullReady :: Node
pullReady =
    leaf
        Spec
            { name = "ready"
            , help = "Turn a draft of ours into a ready pull request: open, ours, a draft by a WIP: or [WIP] prefix; send the title without it, read back. Exits as open"
            , start = ReadyDraft Nothing False
            , flags = [dryRunFlag ["d"] $ \v d -> d {readyDryRun = v}]
            , args = ([positional "PR" "a pull request number above 0" forgeNumber $ \v d -> d {readyNumber = Just v}], Nothing)
            , finish = \_ d -> do
                number <- need "usage: larp-tools pr ready [--dry-run] PR" d.readyNumber
                pure $ PullReady PullReadyOptions {number, dryRun = d.readyDryRun}
            }


-- | @comment@ on its way.
data CommentDraft = CommentDraft
    { commentNumber :: Maybe ForgeNumber
    , commentBody :: Maybe FilePath
    , commentSeenAfter :: Maybe UTCTime
    , commentDryRun :: Bool
    }


comment :: Node
comment =
    leaf
        Spec
            { name = "comment"
            , help = "Comment on issue or pull request N on the host's upstream: privacy scan, one line per paragraph, the thread not locked, no newer activity; post, read back. Prints COMMENT ID URL. Exits: 1 the thread could not be read, 2 usage or a wrapped body, 3 locked or refused (nothing posted; a 403 is not permitted for this account), 4 privacy, 5 posted but not as written (fix by hand), 7 newer activity"
            , start = CommentDraft Nothing Nothing Nothing False
            , flags =
                [ valued ["body"] "FILE" "The comment (UTF-8, one line per paragraph); others' activity after its mtime must have been read" filePath $
                    \v d -> d {commentBody = Just v}
                , seenAfterFlag $ \v d -> d {commentSeenAfter = Just v}
                , dryRunFlag ["d"] $ \v d -> d {commentDryRun = v}
                ]
            , args = ([positional "N" "an issue or pull request number above 0" forgeNumber $ \v d -> d {commentNumber = Just v}], Nothing)
            , finish = \_ d -> do
                let usage = "usage: larp-tools comment --body FILE [--seen-after TIME] [--dry-run] N"
                number <- need usage d.commentNumber
                bodyFile <- need ("give --body FILE; " <> usage) d.commentBody
                pure $ CommentPost CommentOptions {number, bodyFile, seenAfter = d.commentSeenAfter, dryRun = d.commentDryRun}
            }


-- | @fetch-base@ on its way.
data FetchDraft = FetchDraft
    { fetchInto :: Maybe FilePath
    , fetchTag :: Maybe Tag
    , fetchKinds :: NonEmpty AssetKind
    , fetchUpstream :: Maybe RepoRef
    }


fetchBase :: Node
fetchBase =
    leaf
        Spec
            { name = "fetch-base"
            , help = "Download upstream's official Linux FULL and UPDATE zips of release TAG from the host, without the token, and keep each only if its checksums (the release's SHA256SUMS.txt, the notes' NAME  HEX lines) name it, agree and match. Prints one line per zip: KIND PATH SHA256 SOURCES. Exits: 1 a forge, download or disk failure, 2 usage or the folder, 3 the release lacks a zip or a checksum, 4 a checksum refused a zip"
            , start = FetchDraft Nothing Nothing (FullZip :| [UpdateZip]) Nothing
            , flags =
                [ valued ["into"] "DIR" "An existing folder; each zip lands here under its own name" filePath $ \v d -> d {fetchInto = Just v}
                , valued ["only"] "full|update" "Fetch only the full or the update zip" assetKind $ \v d -> d {fetchKinds = v :| []}
                , valued ["upstream"] "OWNER/NAME" "Refuse unless the host's upstream is this repository" repoRef $
                    \v d -> d {fetchUpstream = Just v}
                ]
            , args = ([positional "TAG" "a tag" (fmap Tag . nonEmptyText) $ \v d -> d {fetchTag = Just v}], Nothing)
            , finish = \_ d -> do
                let usage = "usage: larp-tools fetch-base --into DIR [--only full|update] [--upstream OWNER/NAME] TAG"
                tag <- need usage d.fetchTag
                into <- need ("give --into DIR; " <> usage) d.fetchInto
                pure $ FetchBase FetchBaseOptions {tag, into, kinds = d.fetchKinds, upstreamGuard = d.fetchUpstream}
            }


-- | A @release@ command on its way: the flags all three take, and what
-- only this one takes.
data ReleaseDraft only = ReleaseDraft
    { releaseTag :: Maybe Tag
    , releaseTitle :: Maybe Text
    , releaseBody :: Maybe FilePath
    , releaseZip :: Maybe FilePath
    , releaseCommit :: Maybe Sha
    , releaseFork :: Maybe RepoRef
    , releaseOnly :: only
    }


-- | @release update@'s own flags on their way.
data UpdateDraft = UpdateDraft
    { updateTarget :: Maybe BranchName
    , updateRepo :: Maybe FilePath
    , updateReleaseId :: Maybe ReleaseId
    }


-- | A @release@ command: its help, its own flags over what only it takes
-- (starting from the flags' first value), and the action they make.
release :: Name -> Help -> ([Flag only], only) -> (only -> Either String ReleaseAction) -> Node
release name help (ownFlags, startOnly) action =
    leaf
        Spec
            { name
            , help
            , start = ReleaseDraft Nothing Nothing Nothing Nothing Nothing Nothing startOnly
            , flags =
                [ valued ["tag"] "TAG" "The release's tag" (fmap Tag . nonEmptyText) $ \v d -> d {releaseTag = Just v}
                , valued ["title"] "TEXT" "The release's title" nonEmptyText $ \v d -> d {releaseTitle = Just v}
                , valued ["body"] "FILE" "The release's notes (UTF-8)" filePath $ \v d -> d {releaseBody = Just v}
                , valued ["zip"] "FILE" "The release's one asset, uploaded under its file name" filePath $ \v d -> d {releaseZip = Just v}
                , valued
                    ["commit"]
                    "SHA"
                    "create: the inputs commit (branch and new tag); update: the new inputs commit (branch); verify: the tag's commit"
                    sha
                    $ \v d -> d {releaseCommit = Just v}
                ]
                    <> map (onPart (.releaseOnly) (\v d -> d {releaseOnly = v})) ownFlags
                    <> [ valued ["fork"] "OWNER/NAME" "Refuse unless the host's fork is this repository" repoRef $
                            \v d -> d {releaseFork = Just v}
                       ]
            , args = ([], Nothing)
            , finish = \_ d -> do
                tag <- need "give --tag" d.releaseTag
                title <- need "give --title" d.releaseTitle
                bodyFile <- need "give --body" d.releaseBody
                zipFile <- need "give --zip" d.releaseZip
                commit <- need "give --commit" d.releaseCommit
                releaseAction <- action d.releaseOnly
                pure $ Release releaseAction ReleaseOptions {tag, title, bodyFile, zipFile, commit, forkGuard = d.releaseFork}
            }


createHelp, updateHelp, verifyHelp :: Help
createHelp =
    "Create our release on the fork: no release or tag of TAG yet, the branch at the commit; create it (published, not a pre-release), upload the zip, read back. Exits: 1 a read failed (nothing written), 2 usage, 3 refused (nothing written), 5 written but not as planned (fix by hand)"
updateHelp =
    "Update our release of TAG: the tag's commit an ancestor of the new commit, play's tree unchanged outside the inputs folder, the branch at the new commit; upload the new zip, delete the other assets, replace title and body, read back. Exits as create"
verifyHelp =
    "Read our release of TAG back and compare it with the title, notes, zip and the tag's commit. Exits: 0 as expected, 1 different or unreadable, 2 usage"


createFlags :: ([Flag (Maybe BranchName)], Maybe BranchName)
createFlags = ([targetFlag const], Nothing)


createAction :: Maybe BranchName -> Either String ReleaseAction
createAction target = CreateAction <$> need "give --target" target


updateFlags :: ([Flag UpdateDraft], UpdateDraft)
updateFlags =
    (
        [ targetFlag $ \v d -> d {updateTarget = v}
        , valued ["repo"] "DIR" "update: a local repository holding both commits" filePath $ \v d -> d {updateRepo = Just v}
        , valued ["release-id"] "N" "update: the release must still be this one" (fmap ReleaseId . positiveNumber) $
            \v d -> d {updateReleaseId = Just v}
        ]
    , UpdateDraft Nothing Nothing Nothing
    )


updateAction :: UpdateDraft -> Either String ReleaseAction
updateAction d = do
    target <- need "give --target" d.updateTarget
    repo <- need "give --repo" d.updateRepo
    pure $ UpdateAction target repo d.updateReleaseId


verifyAction :: () -> Either String ReleaseAction
verifyAction () = Right VerifyAction


-- | @publish@ on its way.
data PublishDraft = PublishDraft
    { draftStep :: Maybe Step
    , draftUnplayed :: Bool
    , draftUpdate :: Bool
    , draftLead :: Maybe FilePath
    , draftTime :: Maybe Stamp
    , draftOut :: Maybe FilePath
    , draftPlay :: Maybe FilePath
    , draftList :: Maybe FilePath
    , draftBaseZip :: Maybe FilePath
    , draftDryRun :: Bool
    }


publish :: Node
publish =
    leaf
        Spec
            { name = "publish"
            , help =
                "Publish the play build as a release on the host's fork, by steps: check (the played install, the base release and its UPDATE zip, the list, the fork), inputs (the facts and the inputs commit), package (the UPDATE zip), notes (the release body), push (the snapshot branch), release (create it, upload, read back); all runs them in order. Paths come from the config's [publish] table. Exits: 1 refused or failed (nothing public written), 2 usage or config, 5 written but not as planned (fix by hand)"
            , start = PublishDraft Nothing False False Nothing Nothing Nothing Nothing Nothing Nothing False
            , flags =
                [ flagBool ["unplayed"] (\v d -> d {draftUnplayed = v}) "A snapshot nobody ran: the texts say it was not tested locally; push and release need it again"
                , flagBool ["update"] (\v d -> d {draftUpdate = v}) "Replace the zip and body of the release already made for this snapshot (--time names it); push and release need it again"
                , valued ["lead"] "FILE" "inputs: markdown printed first in the notes (what this release is for), recorded as lead.md" filePath $ \v d -> d {draftLead = Just v}
                , valued ["time"] "YYYYMMDDTHHMMSSZ" "check: the snapshot's time instead of now (it names the snapshot)" stamp $ \v d -> d {draftTime = Just v}
                , valued ["out"] "DIR" "The out folder (default: [publish] out)" filePath $ \v d -> d {draftOut = Just v}
                , valued ["play"] "DIR" "The played install (default: [publish] played-install)" filePath $ \v d -> d {draftPlay = Just v}
                , valued ["list"] "FILE" "The play list (default: [publish] play-list)" filePath $ \v d -> d {draftList = Just v}
                , valued ["base-zip"] "FILE" "package: the base release's UPDATE zip, instead of the one check fetched" filePath $ \v d -> d {draftBaseZip = Just v}
                , flagBool ["dry-run", "d"] (\v d -> d {draftDryRun = v}) "Run every step, but push and release print what they would do instead"
                ]
            , args = ([positional "STEP" "check, inputs, package, notes, push, release or all" publishStep $ \v d -> d {draftStep = Just v}], Nothing)
            , finish = \_ d -> do
                step <- need "usage: larp-tools publish [--unplayed] [--update] [--lead FILE] [--time T] [--out DIR] [--play DIR] [--list FILE] [--base-zip FILE] [--dry-run] check|inputs|package|notes|push|release|all" d.draftStep
                pure $
                    Publish
                        PublishOptions
                            { step
                            , unplayed = d.draftUnplayed
                            , update = d.draftUpdate
                            , lead = d.draftLead
                            , snapshotTime = d.draftTime
                            , out = d.draftOut
                            , play = d.draftPlay
                            , list = d.draftList
                            , baseZip = d.draftBaseZip
                            , dryRun = d.draftDryRun
                            }
            }


-- | @log removal@ on its way.
data RemovalDraft = RemovalDraft
    { removalLog :: Maybe FilePath
    , removalJson :: Bool
    , removalBefore :: Natural
    }


logRemoval :: Node
logRemoval =
    leaf
        Spec
            { name = "removal"
            , help = "Read each host GPU device removal in a play log (ANSI colours stripped, streamed): the error and its HRESULT, how long the submitting thread was between submissions, the submissions in flight oldest first, the stuck one (the oldest unfinished) with its lists, their pipelines and last noted commands, the programs it binds counted once, the last frame line, the stall reports, and the card times before the stop. Lines said twice count once. Reads no config. Exits: 0 found, 1 the log could not be read, 2 usage, 3 no device removal found"
            , start = RemovalDraft Nothing False 30
            , flags =
                [ flagBool ["json"] (\v d -> d {removalJson = v}) "Print the typed result as JSON"
                , valued ["before"] "SECS" "How far before the stop the card times reach (default 30)" seconds $
                    \v d -> d {removalBefore = v}
                ]
            , args = ([positional "PLAY_LOG" "a file" filePath $ \v d -> d {removalLog = Just v}], Nothing)
            , finish = \shared d -> do
                let usage = "usage: larp-tools log removal [--json] [--before SECS] PLAY_LOG"
                playLog <- need usage d.removalLog
                case (shared.configFile, shared.selectedHost) of
                    (Nothing, Nothing) -> Right $ LogRemoval LogRemovalOptions {playLog, json = d.removalJson, beforeSeconds = d.removalBefore}
                    _ -> Left "log removal reads no config and no host: drop --config and --host"
            }


-- | @shader info@ on its way.
data InfoDraft = InfoDraft
    { infoRev :: Maybe Text
    , infoBase :: Maybe Text
    , infoAll :: Bool
    , infoHashes :: [ProgramHash]
    , infoSettings :: SettingsSpec
    , infoJson :: Bool
    , infoCores :: Maybe CoreChoice
    , infoRepo :: Maybe FilePath
    , infoShaders :: Maybe FilePath
    }


shaderInfo :: Node
shaderInfo =
    leaf
        Spec
            { name = "info"
            , help = "What a larp revision's translator makes of the title's shader programs, by hash or --all: name and stage, loops (header, cap, nesting, the worst case a lane), whether the loop budget applies, rules by hash, the replacement shader, and the translation's SHA-256; with --base, whether it changed. Builds the revision's adapter in a worktree (cached), runs where the CPU policy says. Reads [shader] and [cpu] from the config if there is one. Exits: 0 done, 1 a revision, build or run failed, 2 usage or config, 3 a hash is in no container of the file"
            , start = InfoDraft Nothing Nothing False [] noOverrides False Nothing Nothing Nothing
            , flags =
                [ valued ["rev", "r"] "REV" "The revision to translate with (default HEAD of the checkout)" nonEmptyText $ \v d -> d {infoRev = Just v}
                , valued ["base", "b"] "REV" "Also translate with this revision and say what changed" nonEmptyText $ \v d -> d {infoBase = Just v}
                , flagBool ["all"] (\v d -> d {infoAll = v}) "Every program in the file: a summary by stage (--json lists each)"
                , valued ["settings"] "KEY=VALUE,..." "The translator's settings: wave=32|64, vendor=nvidia|amd|other, wine, single-return, point-loads, loop-exit, join-edges =on|off (default: wave 32, nvidia, Wine, and what the game sets there)" settingsSpec $
                    \v d -> d {infoSettings = v}
                , flagBool ["json"] (\v d -> d {infoJson = v}) "Print the typed report as JSON"
                , valued ["cores"] "auto|all|e|LIST" "Where to run: the policy (efficiency cores at nice 19 while the game runs), every core, the efficiency cores, or CPUs such as 0-7,16 (default: the config's [cpu] default, else auto)" coreChoice $
                    \v d -> d {infoCores = Just v}
                , valued ["repo"] "DIR" "The larp checkout (default: [shader] repo, else the current folder)" filePath $ \v d -> d {infoRepo = Just v}
                , valued ["shaders"] "FILE" "The title's shader file (default: [shader] file)" filePath $ \v d -> d {infoShaders = Just v}
                ]
            , args = ([], Just $ positional "[HASH]" "16 hex digits" programHash $ \v d -> d {infoHashes = d.infoHashes <> [v]})
            , finish = \shared d -> do
                let usage = "usage: larp-tools shader info [--rev REV] [--base REV] [--settings K=V,...] [--json] [--cores auto|all|e|LIST] (--all | HASH...)"
                selection <- case (d.infoAll, d.infoHashes) of
                    (True, []) -> Right AllPrograms
                    (False, h : hs) -> Right $ Programs $ h :| hs
                    (True, _) -> Left $ "give --all or hashes, not both; " <> usage
                    (False, []) -> Left usage
                case shared.selectedHost of
                    Just _ -> Left "shader info uses no forge: drop --host"
                    Nothing ->
                        Right $
                            ShaderInfo
                                ShaderInfoOptions
                                    { rev = d.infoRev
                                    , base = d.infoBase
                                    , selection
                                    , settings = d.infoSettings
                                    , json = d.infoJson
                                    , cores = d.infoCores
                                    , repo = d.infoRepo
                                    , shaders = d.infoShaders
                                    }
            }


-- | @mutate@ on its way.
data MutateDraft = MutateDraft
    { mutatePlan :: Maybe FilePath
    , mutateCores :: Maybe CoreChoice
    , mutateJobs :: Maybe Natural
    , mutateTimeout :: Maybe Natural
    , mutateKeep :: Bool
    , mutateJson :: Bool
    }


mutateCommand :: Node
mutateCommand =
    leaf
        Spec
            { name = "mutate"
            , help = "Run a mutation plan (TOML): each mutant, one exact edit of one file, in a copy of its own (a git worktree of the folder as it is now, or a plain copy), built and tested side by side where the CPU policy says. Verdicts: killed (the tests failed), survived, no compile (the build failed: not a kill), timed out, refused (its from text is not in the file exactly once), broken (copy or setup). The unmutated baseline runs first. The original is only read; copies go unless --keep. Reads [cpu] from the config if there is one. Exits: 0 every mutant killed, 1 one survived, did not compile, timed out or broke, 2 usage or a bad plan, 3 the baseline failed"
            , start = MutateDraft Nothing Nothing Nothing Nothing False False
            , flags =
                [ valued ["cores"] "auto|all|e|LIST" "Where to run: the policy (efficiency cores at nice 19 while the game runs), every core, the efficiency cores, or CPUs such as 0-7,16 (default: the config's [cpu] default, else auto)" coreChoice $
                    \v d -> d {mutateCores = Just v}
                , valued ["jobs", "j"] "N" "Mutants at once (default: a quarter of the CPUs taken, at least 1)" positiveNumber $ \v d -> d {mutateJobs = Just v}
                , valued ["timeout"] "SECS" "Seconds per mutant, its steps together; also the baseline's limit (default: ten times the baseline's time and 60)" seconds $
                    \v d -> d {mutateTimeout = Just v}
                , flagBool ["keep"] (\v d -> d {mutateKeep = v}) "Leave every copy and log in place (the report names the folder)"
                , flagBool ["json"] (\v d -> d {mutateJson = v}) "Print the typed outcome as JSON"
                ]
            , args = ([positional "PLAN" "a file" filePath $ \v d -> d {mutatePlan = Just v}], Nothing)
            , finish = \shared d -> do
                planFile <- need "usage: larp-tools mutate [--cores auto|all|e|LIST] [--jobs N] [--timeout SECS] [--keep] [--json] PLAN.toml" d.mutatePlan
                case shared.selectedHost of
                    Just _ -> Left "mutate uses no forge: drop --host"
                    Nothing ->
                        Right $
                            Mutate
                                MutateOptions
                                    { planFile
                                    , cores = d.mutateCores
                                    , jobs = d.mutateJobs
                                    , timeout = d.mutateTimeout
                                    , keep = d.mutateKeep
                                    , json = d.mutateJson
                                    }
            }


-- | @--target@, for @create@ and @update@.
targetFlag :: (Maybe BranchName -> a -> a) -> Flag a
targetFlag set = valued ["target"] "BRANCH" "create, update: the snapshot branch" branch $ set . Just
