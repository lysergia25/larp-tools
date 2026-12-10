{- | @publish inputs@: the facts, the records of how the release is made,
and the inputs commit.
-}
module LarpTools.Publish.Steps.Inputs
    ( stepInputs
    , releaseEnv
    , hostRecord
    ) where

import Control.Monad (forM, forM_, unless, when)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.Bifunctor (first)
import Data.Text (Text)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import System.FilePath ((</>))

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Files (pathExists, readBytes, removeTree, writeBytes)
import LarpTools.Forge.Types (BranchName (..), HostId (..), Login (..), Tag (..), renderRepoRef, renderSha)
import LarpTools.Publish.Changes (ChangesInput (..), describeChangesError, gatherFacts)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.Facts (encodeFacts, retarget)
import LarpTools.Publish.Internal (Run, Steps, fileOp, git, gitWrite, loadState, ownWords, refuseAll, refuseLeft, utf8, writeState)
import LarpTools.Publish.Markup (Site (..), notifyProblems)
import LarpTools.Publish.Numbers (shiftBy, shiftFrom)
import LarpTools.Publish.PlayList (Names (..), parsePlayList, renderStamp, stampTime)
import LarpTools.Publish.PublicText (termProblems)
import LarpTools.Publish.State (Inputs (..), Play (..), Shaders (..), State (..), TesterOf (..), UpdateOf (..), shellQuote, stateNames)
import LarpTools.Publish.Tester (TestBuild (..), testerFacts)
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Release.Spec (CacheRule (..), ReleaseSpec (..), cacheLabel)
import LarpTools.Repo (CommitInfo (..), InputFile (..), InputsCommit (..), MergeFilter (..), Walk (..), changedPaths, commitInfo, mergeBase, revList, writeInputsCommit)


-- | @inputs@: the facts and the inputs commit (no ref moves); for a test
-- build, 'testInputs'.
stepInputs :: (Steps es) => PublishInput -> Run es [Text]
stepInputs input = do
    state <- loadState input
    case state.tester of
        Just t -> testInputs input.settings state t
        Nothing -> releaseInputs input state


-- | A release's facts, records and inputs commit.
releaseInputs :: (Steps es) => PublishInput -> State -> Run es [Text]
releaseInputs input state = do
    let s = input.settings
    when ((state.play == NotPlayed) /= input.flags.unplayed) $
        throwE $
            Refused $
                "the check step ran with UNPLAYED=" <> (if state.play == NotPlayed then "1" else "0") <> ": run inputs with the same --unplayed"
    let names = stateNames state
    listText <- utf8 s.listFile =<< fileOp (readBytes s.listFile)
    list <- refuseLeft $ parsePlayList listText
    switchesText <- utf8 s.switchesFile =<< fileOp (readBytes s.switchesFile)
    template <- fileOp $ readBytes s.templateFile
    facts <-
        ExceptT $
            first (Refused . describeChangesError)
                <$> gatherFacts
                    ChangesInput
                        { site = s.site
                        , owner = s.owner
                        , agent = s.agent
                        , release = state.release
                        , baseCommit = state.baseCommit
                        , commit = state.played
                        , snapshot = names.snapshot
                        , list
                        , switchesName = T.pack s.switchesFile
                        , switchesText
                        , cacheRules = s.spec.cacheRules
                        }
    lead <- forM input.flags.lead $ \file -> do
        exists <- lift $ pathExists file
        unless exists $ throwE $ Refused $ "--lead names no file: " <> T.pack file
        text <- utf8 file =<< fileOp (readBytes file)
        when (T.null $ T.strip text) $ throwE $ Refused $ "the lead " <> T.pack file <> " is blank"
        case notifyProblems text of
            [] -> pure ()
            problems -> throwE $ Refused $ "the lead would notify upstream: " <> T.intercalate "; " problems
        refuseAll $ ownWords s "the lead" text
        pure text
    let records =
            [ ("release.env", TE.encodeUtf8 $ releaseEnv state, False)
            , ("facts.json", encodeFacts facts, False)
            , ("forge.env", TE.encodeUtf8 $ hostRecord s, False)
            , ("INSTALL.md", template, False)
            , ("larp-tools.txt", TE.encodeUtf8 $ "larp-tools " <> s.toolVersion <> "\n", False)
            ]
                <> [("lead.md", TE.encodeUtf8 text, False) | Just text <- [lead]]
        dir = s.out </> "inputs"
    refuseAll $ concat [termProblems s.site.web s.terms (T.pack name) (TE.decodeUtf8Lenient bytes) | (name, bytes, _) <- records]
    lift $ removeTree dir
    forM_ records $ \(name, bytes, exec) -> fileOp $ writeBytes (dir </> name) bytes exec
    let parent = maybe state.played (.oldTip) state.update
        subject = "Release inputs for " <> names.snapshot.unBranchName <> maybe "" (const " (update)") state.update
    commit <-
        gitWrite "the inputs commit" $
            writeInputsCommit
                InputsCommit
                    { treeOf = state.played
                    , parent
                    , files = [InputFile {path = s.spec.inputsDir <> "/" <> T.pack name, bytes, executable = exec} | (name, bytes, exec) <- records]
                    , message = subject
                    , time = floor $ utcTimeToPOSIXSeconds $ stampTime state.stamp
                    , scratchIndex = s.out </> "inputs.index"
                    }
    fileOp $ writeBytes (s.out </> "facts.json") (encodeFacts $ retarget commit facts) False
    writeState s state {inputs = Just Inputs {commit, packaged = Nothing}}
    pure ["inputs: " <> renderSha commit <> " (on " <> renderSha parent <> ")"]


-- | A test build's facts: those of the play it leaves (the list
-- describes that), with its own commits past play as an extra change and
-- its own shader cache label. No records and no inputs commit: the
-- build's own commit is packaged as it is, and nothing is pushed.
testInputs :: (Steps es) => PublishSettings -> State -> TesterOf -> Run es [Text]
testInputs s state t = do
    let names = stateNames state
        playName = s.playBranch.unBranchName
    listText <- utf8 s.listFile =<< fileOp (readBytes s.listFile)
    list <- refuseLeft $ parsePlayList listText
    switchesText <- utf8 s.switchesFile =<< fileOp (readBytes s.switchesFile)
    onPlay <- git "merge-base" $ mergeBase (renderSha state.played) playName
    facts <-
        ExceptT $
            first (Refused . describeChangesError)
                <$> gatherFacts
                    ChangesInput
                        { site = s.site
                        , owner = s.owner
                        , agent = s.agent
                        , release = state.release
                        , baseCommit = state.baseCommit
                        , commit = onPlay
                        , snapshot = names.snapshot
                        , list
                        , switchesName = T.pack s.switchesFile
                        , switchesText
                        , cacheRules = s.spec.cacheRules
                        }
    own <- git "rev-list" $ revList Walk {tips = [renderSha state.played], hidden = [renderSha onPlay], hiddenRemotes = [], merges = NoMerges}
    subjects <- forM (reverse own) $ \c -> (.subject) <$> git "log" (commitInfo c)
    paths <- git "diff" $ changedPaths state.baseCommit state.played (map (.path) s.spec.cacheRules)
    let build = TestBuild {branch = t.branch, commit = state.played}
        tested = testerFacts build (cacheLabel s.spec.cacheRules paths) subjects facts
    fileOp $ writeBytes (s.out </> "facts.json") (encodeFacts tested) False
    writeState s state {inputs = Just Inputs {commit = state.played, packaged = Nothing}}
    pure
        [ "inputs: test build of "
            <> t.branch.unBranchName
            <> " at "
            <> renderSha state.played
            <> ": the facts of play at "
            <> T.take 12 (renderSha onPlay)
            <> ", and "
            <> T.pack (show $ length subjects)
            <> " commit(s) past it; no inputs commit"
        ]


-- | @release.env@: the snapshot's names and what it is built from.
releaseEnv :: State -> Text
releaseEnv state =
    T.unlines
        [ k <> "=" <> shellQuote v
        | (k, v) <-
            [ ("TIME", renderStamp state.stamp)
            , ("SNAPSHOT", names.snapshot.unBranchName)
            , ("TAG", names.tag.unTag)
            , ("RELEASE", state.release.unTag)
            , ("PLAYED", renderSha state.played)
            , ("BASE_COMMIT", renderSha state.baseCommit)
            , ("ZIP", names.zipName)
            , ("TITLE", names.title)
            , ("UNPLAYED", if state.play == NotPlayed then "1" else "0")
            , ("SHADERS", case state.shaders of Official -> "official"; Built -> "built")
            ]
        ]
  where
    names = stateNames state


-- | @forge.env@: the host the release was made on, as a record.
hostRecord :: PublishSettings -> Text
hostRecord s =
    T.unlines
        [ k <> "=" <> shellQuote v
        | (k, v) <-
            [ ("FORGE_URL", s.site.web)
            , ("UPSTREAM", renderRepoRef s.site.upstream)
            , ("FORK", renderRepoRef s.site.fork)
            , ("FORK_REMOTE", s.forkRemote)
            , ("FORGE_USER", s.gitUser.unLogin)
            , ("BRANCH_OWNER", s.owner)
            , ("NUMBER_SHIFT_FROM", shiftText $ shiftFrom s.site.shift)
            , ("NUMBER_SHIFT_BY", shiftText $ shiftBy s.site.shift)
            , ("LARP_TOOLS_HOST", s.hostId.unHostId)
            ]
        ]
  where
    shiftText n = if shiftBy s.site.shift == 0 then "" else T.pack (show n)
