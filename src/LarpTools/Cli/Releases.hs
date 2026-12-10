{- | The commands about releases: @fetch-base@ (upstream's official zips),
@release create|update|verify@ (ours on the fork), @publish@ (the play
build as one, by steps, or a test build) and @package list|rm@ (the test
builds).
-}
module LarpTools.Cli.Releases
    ( fetchBase
    , releaseGroup
    , publish
    , packageGroup
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import System.Console.CmdArgs.Explicit (Flag, Help, Name, flagBool)

import LarpTools.Cli.Internal.Node (Node, Spec (..), group, leaf, onPart)
import LarpTools.Cli.Internal.Value
    ( assetKind
    , branch
    , dryRunFlag
    , filePath
    , need
    , nonEmptyText
    , positional
    , positiveNumber
    , publishStep
    , repoRef
    , sha
    , stamp
    , testerName
    , valued
    )
import LarpTools.Cli.Types (Command (..), FetchBaseOptions (..), PackageAction (..), PublishOptions (..), ReleaseAction (..), ReleaseOptions (..))
import LarpTools.Forge.Package (PackageVersion (..))
import LarpTools.Forge.Release (ReleaseId (..))
import LarpTools.Forge.Types (BranchName, RepoRef, Sha, Tag (..))
import LarpTools.Publish.PlayList (Stamp)
import LarpTools.Publish.Step (Step (..))
import LarpTools.Publish.Tester (TesterName)
import LarpTools.Release.AssetKind (AssetKind (..))


-- | @release@: create, update, verify.
releaseGroup :: Node
releaseGroup =
    group
        "release"
        "Our release on the fork: create, update, verify"
        "give a release command (create, update, verify)"
        [release "create" createHelp createFlags createAction, release "update" updateHelp updateFlags updateAction, release "verify" verifyHelp ([], ()) verifyAction]


-- | @fetch-base@ on its way.
data FetchDraft = FetchDraft
    { fetchInto :: Maybe FilePath
    , fetchTag :: Maybe Tag
    , fetchKinds :: NonEmpty AssetKind
    , fetchUpstream :: Maybe RepoRef
    }


-- | @fetch-base@: upstream's official zips of a release, verified.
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


-- | @--target@, for @create@ and @update@.
targetFlag :: (Maybe BranchName -> a -> a) -> Flag a
targetFlag set = valued ["target"] "BRANCH" "create, update: the snapshot branch" branch $ set . Just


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
    , draftTester :: Maybe TesterName
    }


-- | @publish@: the play build as a release on the fork, by steps.
publish :: Node
publish =
    leaf
        Spec
            { name = "publish"
            , help =
                "Publish the play build as a release on the host's fork, by steps: check (the played install, the base release and its UPDATE zip, the list, the fork), inputs (the facts and the inputs commit), package (the UPDATE zip), notes (the release body), push (the snapshot branch), release (create it, upload, read back, delete the test builds its play holds); all runs them in order. With --tester NAME, a test build of the install instead: check, inputs, package, then upload (the zip as version NAME-<commit> of the fork owner's generic package larp-test, read back without the token); no tag, branch or release. Paths come from the config's [publish] table. Exits: 1 refused or failed (nothing public written), 2 usage or config, 5 written but not as planned (fix by hand)"
            , start = PublishDraft Nothing False False Nothing Nothing Nothing Nothing Nothing Nothing False Nothing
            , flags =
                [ flagBool ["unplayed"] (\v d -> d {draftUnplayed = v}) "A snapshot nobody ran: the texts say it was not tested locally; push and release need it again"
                , flagBool ["update"] (\v d -> d {draftUpdate = v}) "Replace the zip and body of the release already made for this snapshot (--time names it); push and release need it again"
                , valued ["lead"] "FILE" "inputs: markdown printed first in the notes (what this release is for), recorded as lead.md" filePath $ \v d -> d {draftLead = Just v}
                , valued ["time"] "YYYYMMDDTHHMMSSZ" "check: the snapshot's time instead of now (it names the snapshot)" stamp $ \v d -> d {draftTime = Just v}
                , valued ["out"] "DIR" "The out folder (default: [publish] out)" filePath $ \v d -> d {draftOut = Just v}
                , valued ["play"] "DIR" "The played install (default: [publish] played-install)" filePath $ \v d -> d {draftPlay = Just v}
                , valued ["list"] "FILE" "The play list (default: [publish] play-list)" filePath $ \v d -> d {draftList = Just v}
                , valued ["base-zip"] "FILE" "package: the base release's UPDATE zip, instead of the one check fetched" filePath $ \v d -> d {draftBaseZip = Just v}
                , flagBool ["dry-run", "d"] (\v d -> d {draftDryRun = v}) "Run every step, but push, release and upload print what they would do instead"
                , valued ["tester"] "NAME" "A test build of the install (--play; any branch, a clean build), uploaded as larp-test NAME-<commit> instead of released" testerName $
                    \v d -> d {draftTester = Just v}
                ]
            , args = ([positional "STEP" "check, inputs, package, notes, push, release, upload or all" publishStep $ \v d -> d {draftStep = Just v}], Nothing)
            , finish = \_ d -> do
                step <- need "usage: larp-tools publish [--unplayed] [--update] [--lead FILE] [--time T] [--out DIR] [--play DIR] [--list FILE] [--base-zip FILE] [--tester NAME] [--dry-run] check|inputs|package|notes|push|release|upload|all" d.draftStep
                testerRules d step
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
                            , tester = d.draftTester
                            }
            }


-- | A test build has its own steps and none of a release's flags; only
-- a test build uploads.
testerRules :: PublishDraft -> Step -> Either String ()
testerRules d step = case d.draftTester of
    Nothing
        | step == UploadStep -> Left "upload is a test build's step: give --tester NAME"
        | otherwise -> Right ()
    Just _
        | step `elem` [NotesStep, PushStep, ReleaseStep] -> Left "--tester: a test build has no notes, push or release step (it uploads)"
        | d.draftUnplayed -> Left "--tester: a test build is of the install; --unplayed is a release's"
        | d.draftUpdate -> Left "--tester: a test build has no release to --update"
        | Just _ <- d.draftLead -> Left "--tester: a test build has no notes for --lead"
        | otherwise -> Right ()


-- | @package@: the test builds in the fork owner's registry.
packageGroup :: Node
packageGroup =
    group
        "package"
        "Test builds (larp-test) in the fork owner's package registry: list, rm"
        "give a package command (list, rm)"
        [packageList, packageRemove]


-- | @package list@.
packageList :: Node
packageList =
    leaf
        Spec
            { name = "list"
            , help = "List the versions of the fork owner's generic package larp-test, newest first, and the quota. Exits: 1 a read failed, 2 usage or config"
            , start = ()
            , flags = []
            , args = ([], Nothing)
            , finish = \_ () -> Right $ Package PackageList
            }


-- | @package rm@ on its way.
data RemoveDraft = RemoveDraft
    { removeVersion :: Maybe PackageVersion
    , removeDryRun :: Bool
    }


-- | @package rm@.
packageRemove :: Node
packageRemove =
    leaf
        Spec
            { name = "rm"
            , help = "Delete one version of the fork owner's larp-test (as package list names it), then read back that it is gone. Exits: 1 a read failed or it is still there, 2 usage, config or no token, 3 no such version or refused (nothing deleted), 5 the delete may have happened (check by hand)"
            , start = RemoveDraft Nothing False
            , flags = [dryRunFlag ["d"] $ \v d -> d {removeDryRun = v}]
            , args = ([positional "VERSION" "a version" (fmap PackageVersion . nonEmptyText) $ \v d -> d {removeVersion = Just v}], Nothing)
            , finish = \_ d -> do
                version <- need "usage: larp-tools package rm [--dry-run] VERSION" d.removeVersion
                pure $ Package $ PackageRemove version d.removeDryRun
            }
