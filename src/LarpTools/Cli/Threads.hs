{- | The commands that write to a thread's conversation on the
upstream: @review post@, @review request@, @review dismiss@, @pr open@,
@pr ready@ and @comment@.
-}
module LarpTools.Cli.Threads
    ( reviewGroup
    , pullGroup
    , comment
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Data.Time (UTCTime)
import System.Console.CmdArgs.Explicit (flagBool)

import LarpTools.Cli.Internal.Node (Node, Spec (..), group, leaf)
import LarpTools.Cli.Internal.Value
    ( branch
    , dryRunFlag
    , filePath
    , forgeNumber
    , need
    , nonEmptyText
    , positional
    , positiveNumber
    , reviewEvent
    , seenAfterFlag
    , sha
    , shaPrefix
    , valued
    )
import LarpTools.Cli.Types
    ( Command (..)
    , CommentOptions (..)
    , PullOpenOptions (..)
    , PullReadyOptions (..)
    , ReviewDismissOptions (..)
    , ReviewPostOptions (..)
    , ReviewRequestOptions (..)
    )
import LarpTools.Forge.Review (ReviewEvent, ReviewId (..))
import LarpTools.Forge.Types (BranchName, ForgeNumber, Login (..), Sha, ShaPrefix)


-- | @review@: post, request, dismiss.
reviewGroup :: Node
reviewGroup =
    group
        "review"
        "Reviews: post, request, dismiss"
        "give a review command (post, request, dismiss)"
        [reviewPost, reviewRequest, reviewDismiss]


-- | @pr@: open, ready.
pullGroup :: Node
pullGroup = group "pr" "Our pull requests: open, ready" "give a pr command (open, ready)" [pullOpen, pullReady]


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


-- | @comment@: a comment in a thread's conversation.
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
