{-# LANGUAGE TypeFamilies #-}

{- | One local repository (the larp checkout) as publishing asks it and
changes it, through the @git@ program. 'Repo' only reads: commits, refs,
trees, logs, and one remote's refs ('remoteRefs', the forge's pull
request heads). 'RepoWrites' makes the inputs commit (objects only, no
ref moves), fetches a branch, and pushes one; the push alone carries the
token, as an @http.extraHeader@ in git's environment. Git runs without
the token's variables in its environment and never prompts.

There is no fake: tests run these interpreters on scratch repositories,
so what they check is what git does.
-}
module LarpTools.Repo
    ( -- * Reading
      Repo (..)
    , CommitInfo (..)
    , RefFilter (..)
    , Walk (..)
    , MergeFilter (..)
    , TreeFile (..)
    , walkFrom
    , resolveCommit
    , resolveTree
    , isAncestorOf
    , changedPaths
    , treesMatchOutside
    , firstParents
    , refsUnder
    , revList
    , mergeBase
    , reflog
    , commitInfo
    , grepWord
    , showFile
    , treeFiles
    , remoteUrl
    , remoteRefs
    , runRepoProcess

      -- * Writing
    , RepoWrites (..)
    , InputsCommit (..)
    , InputFile (..)
    , Push (..)
    , Pushes (..)
    , writeInputsCommit
    , fetchBranch
    , pushBranch
    , runRepoWritesProcess
    ) where

import Control.Exception (IOException, try)
import Control.Monad (foldM, void)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Time (Day, defaultTimeLocale, parseTimeM)
import Effectful (Dispatch (Dynamic), DispatchOf, Eff, Effect, IOE, liftIO, (:>))
import Effectful.Dispatch.Dynamic (interpret_, send)
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process.Typed (byteStringInput, nullStream, proc, readProcess, setEnv, setStdin)
import Text.Read (readMaybe)

import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Encoding.Error qualified as TE
import System.Directory qualified as Directory

import LarpTools.Config.Token (EnvVar (..), GitAuth, gitAuthEnvironment)
import LarpTools.Forge.Types (BranchName (..), Sha, UserAgent, mkSha, renderSha, renderUserAgent)
import LarpTools.Git (GitFailure (..))
import LarpTools.IOProblem (describeIOProblem, ioProblem)


-- | Reading the repository.
data Repo :: Effect where
    ResolveCommit :: Text -> Repo m (Either GitFailure (Maybe Sha))
    ResolveTree :: Sha -> Repo m (Either GitFailure Text)
    IsAncestorOf :: Sha -> Sha -> Repo m (Either GitFailure Bool)
    ChangedPaths :: Sha -> Sha -> [Text] -> Repo m (Either GitFailure [Text])
    TreesMatchOutside :: Sha -> Sha -> [Text] -> Repo m (Either GitFailure Bool)
    FirstParents :: Sha -> Sha -> Repo m (Either GitFailure [([Sha], Text)])
    RefsUnder :: RefFilter -> Text -> Repo m (Either GitFailure [(Text, Sha)])
    RevList :: Walk -> Repo m (Either GitFailure [Sha])
    MergeBase :: Text -> Text -> Repo m (Either GitFailure Sha)
    Reflog :: Text -> Repo m (Either GitFailure [Sha])
    GetCommitInfo :: Sha -> Repo m (Either GitFailure CommitInfo)
    GrepWord :: Sha -> Text -> Repo m (Either GitFailure Bool)
    ShowFile :: Sha -> Text -> Repo m (Either GitFailure ByteString)
    TreeFiles :: Sha -> [Text] -> Repo m (Either GitFailure [TreeFile])
    RemoteUrl :: Text -> Repo m (Either GitFailure Text)
    RemoteRefs :: Text -> UserAgent -> Text -> Repo m (Either GitFailure [(Sha, Text)])


type instance DispatchOf Repo = Dynamic


-- | A commit's subject, its committer date and its commit time (seconds
-- since the epoch).
data CommitInfo = CommitInfo
    { subject :: Text
    , date :: Day
    , time :: Integer
    }
    deriving stock (Eq, Show)


-- | Which refs 'refsUnder' lists.
data RefFilter
    = -- | Those whose tip the commit contains.
      MergedInto Sha
    | -- | Those that contain any of the commits.
      Containing [Sha]
    | -- | Every one.
      AllRefs
    deriving stock (Eq, Show)


-- | A walk of history: commits reachable from the tips and not from the
-- hidden refs or the hidden remote-tracking refs (globs, as @--remotes=@
-- takes them), newest first as @git rev-list@ orders them.
data Walk = Walk
    { tips :: [Text]
    , hidden :: [Text]
    , hiddenRemotes :: [Text]
    , merges :: MergeFilter
    }
    deriving stock (Eq, Show)


-- | Which commits a walk keeps.
data MergeFilter
    = AnyCommit
    | NoMerges
    | OnlyMerges
    deriving stock (Eq, Show, Bounded, Enum)


-- | A walk from tips, hiding nothing.
walkFrom :: [Text] -> Walk
walkFrom tips = Walk {tips, hidden = [], hiddenRemotes = [], merges = AnyCommit}


-- | A file in a commit's tree.
data TreeFile = TreeFile
    { path :: Text
    , executable :: Bool
    }
    deriving stock (Eq, Show)


-- | The commit a ref or id names (peeled), or 'Nothing' when it names
-- none.
resolveCommit :: (Repo :> es) => Text -> Eff es (Either GitFailure (Maybe Sha))
resolveCommit = send . ResolveCommit


-- | A commit's tree id.
resolveTree :: (Repo :> es) => Sha -> Eff es (Either GitFailure Text)
resolveTree = send . ResolveTree


-- | Whether the first commit is the second or one of its ancestors.
isAncestorOf :: (Repo :> es) => Sha -> Sha -> Eff es (Either GitFailure Bool)
isAncestorOf a b = send $ IsAncestorOf a b


-- | The paths that differ between two commits, under the given paths (all
-- paths when none are given).
changedPaths :: (Repo :> es) => Sha -> Sha -> [Text] -> Eff es (Either GitFailure [Text])
changedPaths a b paths = send $ ChangedPaths a b paths


-- | Whether two commits' trees are the same outside the given paths.
treesMatchOutside :: (Repo :> es) => Sha -> Sha -> [Text] -> Eff es (Either GitFailure Bool)
treesMatchOutside a b paths = send $ TreesMatchOutside a b paths


-- | The first-parent line from a base to a commit, oldest first: each
-- commit's parents and subject.
firstParents :: (Repo :> es) => Sha -> Sha -> Eff es (Either GitFailure [([Sha], Text)])
firstParents base commit = send $ FirstParents base commit


-- | The refs under a prefix (such as @refs/remotes/upstream-pr/@) the
-- filter keeps: each full name and tip.
refsUnder :: (Repo :> es) => RefFilter -> Text -> Eff es (Either GitFailure [(Text, Sha)])
refsUnder kept prefix = send $ RefsUnder kept prefix


-- | The commits of a walk.
revList :: (Repo :> es) => Walk -> Eff es (Either GitFailure [Sha])
revList = send . RevList


-- | The best common ancestor of two commits; none is a failure.
mergeBase :: (Repo :> es) => Text -> Text -> Eff es (Either GitFailure Sha)
mergeBase a b = send $ MergeBase a b


-- | The commits a ref's reflog recorded, newest first.
reflog :: (Repo :> es) => Text -> Eff es (Either GitFailure [Sha])
reflog = send . Reflog


-- | A commit's subject, date and time.
commitInfo :: (Repo :> es) => Sha -> Eff es (Either GitFailure CommitInfo)
commitInfo = send . GetCommitInfo


-- | Whether a commit's tree has the text as a whole word in any file.
grepWord :: (Repo :> es) => Sha -> Text -> Eff es (Either GitFailure Bool)
grepWord commit word = send $ GrepWord commit word


-- | A file's bytes in a commit.
showFile :: (Repo :> es) => Sha -> Text -> Eff es (Either GitFailure ByteString)
showFile commit path = send $ ShowFile commit path


-- | The files under the paths in a commit's tree. A symbolic link or a
-- submodule there is a failure.
treeFiles :: (Repo :> es) => Sha -> [Text] -> Eff es (Either GitFailure [TreeFile])
treeFiles commit paths = send $ TreeFiles commit paths


-- | A remote's URL, by its name.
remoteUrl :: (Repo :> es) => Text -> Eff es (Either GitFailure Text)
remoteUrl = send . RemoteUrl


-- | A remote's refs that match a pattern (each id and name), asked over
-- the network with the given User-Agent and no token.
remoteRefs :: (Repo :> es) => Text -> UserAgent -> Text -> Eff es (Either GitFailure [(Sha, Text)])
remoteRefs url agent refPattern = send $ RemoteRefs url agent refPattern


-- | Changing the repository.
data RepoWrites :: Effect where
    WriteInputsCommit :: InputsCommit -> RepoWrites m (Either GitFailure Sha)
    FetchBranch :: Text -> BranchName -> RepoWrites m (Either GitFailure ())
    PushBranch :: Push -> RepoWrites m (Either GitFailure ())


type instance DispatchOf RepoWrites = Dynamic


-- | A commit of one commit's tree plus some files, on a parent, dated: the
-- objects are written, no ref moves. The index used is a scratch file.
data InputsCommit = InputsCommit
    { treeOf :: Sha
    -- ^ The commit whose tree the files are added to.
    , parent :: Sha
    , files :: [InputFile]
    , message :: Text
    , time :: Integer
    -- ^ Author and committer time, seconds since the epoch, UTC.
    , scratchIndex :: FilePath
    }
    deriving stock (Eq, Show)


-- | A file the inputs commit adds.
data InputFile = InputFile
    { path :: Text
    , bytes :: ByteString
    , executable :: Bool
    }
    deriving stock (Eq, Show)


-- | A push of a commit to a remote's branch, with the forge's
-- credentials when the remote is on the forge.
data Push = Push
    { remote :: Text
    , commit :: Sha
    , branch :: BranchName
    , auth :: Maybe GitAuth
    }


-- | Make the inputs commit; its id.
writeInputsCommit :: (RepoWrites :> es) => InputsCommit -> Eff es (Either GitFailure Sha)
writeInputsCommit = send . WriteInputsCommit


-- | Fetch a remote's branch (its objects; @FETCH_HEAD@ only).
fetchBranch :: (RepoWrites :> es) => Text -> BranchName -> Eff es (Either GitFailure ())
fetchBranch remote branch = send $ FetchBranch remote branch


-- | Push a commit to a remote's branch (no force).
pushBranch :: (RepoWrites :> es) => Push -> Eff es (Either GitFailure ())
pushBranch = send . PushBranch


-- | Ask git in the repository, with the given variables (the tokens')
-- removed from its environment.
runRepoProcess :: (IOE :> es) => FilePath -> [EnvVar] -> Eff (Repo : es) a -> Eff es a
runRepoProcess repo withheld = interpret_ $ \case
    ResolveCommit ref ->
        liftIO $
            git' ["rev-parse", "-q", "--verify", T.unpack ref <> "^{commit}"] <&&> \case
                (ExitSuccess, out) -> Just <$> oneSha out
                (ExitFailure 1, _) -> Right Nothing
                (ExitFailure code, _) -> Left $ GitFailed code "rev-parse"
    ResolveTree commit -> liftIO $ fmap (T.strip . text) <$> ok ["rev-parse", "--verify", sha commit <> "^{tree}"]
    IsAncestorOf a b -> liftIO $ yesNo ["merge-base", "--is-ancestor", sha a, sha b]
    ChangedPaths a b paths ->
        liftIO $ fmap (filter (not . T.null) . T.splitOn "\0" . text) <$> ok (["diff", "--name-only", "-z", "--no-ext-diff", sha a, sha b, "--"] <> map T.unpack paths)
    TreesMatchOutside a b paths ->
        liftIO $ yesNo (["diff", "--quiet", "--no-ext-diff", sha a, sha b, "--", "."] <> [":(exclude)" <> T.unpack p | p <- paths])
    FirstParents base commit ->
        liftIO $
            (>>= traverse parentLine . filter (not . T.null) . T.lines . text)
                <$> ok ["log", "--first-parent", "--reverse", "--format=%P%x09%s", sha base <> ".." <> sha commit]
    RefsUnder kept prefix ->
        liftIO $
            (>>= traverse refLine . filter (not . T.null) . T.lines . text)
                <$> ok (["for-each-ref", "--format=%(refname) %(objectname)"] <> filterArgs kept <> [T.unpack prefix])
    RevList walk -> liftIO $ (>>= traverse (oneSha . LBS.fromStrict . TE.encodeUtf8) . T.lines . text) <$> ok (walkArgs walk)
    MergeBase a b -> liftIO $ (>>= oneSha) <$> ok ["merge-base", T.unpack a, T.unpack b]
    Reflog ref ->
        liftIO $
            (>>= traverse (oneSha . LBS.fromStrict . TE.encodeUtf8) . filter (not . T.null) . T.lines . text)
                <$> ok ["reflog", "show", "--format=%H", T.unpack ref, "--"]
    GetCommitInfo commit -> liftIO $ (>>= info) <$> ok ["log", "-1", "--format=%s%x00%cs%x00%ct", sha commit, "--"]
    GrepWord commit word -> liftIO $ yesNo ["grep", "-q", "-w", "-F", "-e", T.unpack word, sha commit, "--"]
    ShowFile commit path -> liftIO $ fmap LBS.toStrict <$> ok ["show", sha commit <> ":" <> T.unpack path]
    TreeFiles commit paths ->
        liftIO $
            (>>= traverse treeLine . filter (not . T.null) . T.splitOn "\0" . text)
                <$> ok (["ls-tree", "-r", "-z", sha commit, "--"] <> map T.unpack paths)
    RemoteUrl name -> liftIO $ fmap (T.strip . text) <$> ok ["remote", "get-url", T.unpack name]
    RemoteRefs url agent refPattern ->
        liftIO $
            (>>= traverse remoteLine . filter (not . T.null) . T.lines . text)
                <$> ( runGit Nothing ["-c", "http.userAgent=" <> T.unpack (renderUserAgent agent), "ls-remote", T.unpack url, T.unpack refPattern] <&&> \case
                        (ExitSuccess, out) -> Right out
                        (ExitFailure code, _) -> Left $ GitFailed code "ls-remote"
                    )
  where
    git' = runGit (Just repo)
    ok args =
        git' args <&&> \case
            (ExitSuccess, out) -> Right out
            (ExitFailure code, _) -> Left $ GitFailed code (T.pack $ unwords $ take 2 args)
    yesNo args =
        git' args <&&> \case
            (ExitSuccess, _) -> Right True
            (ExitFailure 1, _) -> Right False
            (ExitFailure code, _) -> Left $ GitFailed code (T.pack $ unwords $ take 2 args)
    runGit dir args = runGitWith withheld [] dir args Nothing
    parentLine line = case T.splitOn "\t" line of
        [parents, subject] -> (,subject) <$> traverse shaText (T.words parents)
        _ -> Left $ GitOutputUnexpected line
    refLine line = case T.words line of
        [name, tip] -> (name,) <$> shaText tip
        _ -> Left $ GitOutputUnexpected line
    remoteLine line = case T.splitOn "\t" line of
        [tip, name] -> (,name) <$> shaText tip
        _ -> Left $ GitOutputUnexpected line
    treeLine entry = case T.splitOn "\t" entry of
        [meta, path] -> case T.words meta of
            ["100644", "blob", _] -> Right TreeFile {path, executable = False}
            ["100755", "blob", _] -> Right TreeFile {path, executable = True}
            _ -> Left $ GitOutputUnexpected $ "not a plain file: " <> path
        _ -> Left $ GitOutputUnexpected entry
    info out = case T.splitOn "\0" (T.dropWhileEnd (== '\n') $ text out) of
        [subject, day, secs]
            | Just date <- parseTimeM False defaultTimeLocale "%Y-%m-%d" (T.unpack day)
            , Just time <- readMaybe (T.unpack secs) ->
                Right CommitInfo {subject, date, time}
        _ -> Left $ GitOutputUnexpected $ text out
    filterArgs = \case
        MergedInto c -> ["--merged=" <> sha c]
        Containing cs -> ["--contains=" <> sha c | c <- cs]
        AllRefs -> []
    walkArgs walk =
        ["rev-list"]
            <> mergeArgs walk.merges
            <> map T.unpack walk.tips
            <> ( if null walk.hidden && null walk.hiddenRemotes
                    then []
                    else ["--not"] <> map T.unpack walk.hidden <> ["--remotes=" <> T.unpack g | g <- walk.hiddenRemotes]
               )
            <> ["--"]
    mergeArgs = \case
        AnyCommit -> []
        NoMerges -> ["--no-merges"]
        OnlyMerges -> ["--merges"]


-- | Whether pushes are sent, or refused (a dry run).
data Pushes
    = PushesSent
    | PushesRefused
    deriving stock (Eq, Show, Bounded, Enum)


-- | Change the repository; a refused push sends nothing.
runRepoWritesProcess :: (IOE :> es) => Pushes -> FilePath -> [EnvVar] -> Eff (RepoWrites : es) a -> Eff es a
runRepoWritesProcess pushes repo withheld = interpret_ $ \case
    WriteInputsCommit c -> liftIO $ do
        let indexEnv = [("GIT_INDEX_FILE", c.scratchIndex)]
            git env args input =
                runGitWith withheld env (Just repo) args input <&&> \case
                    (ExitSuccess, out) -> Right $ text out
                    (ExitFailure code, _) -> Left $ GitFailed code (T.pack $ unwords $ take 2 args)
            dated = [("GIT_AUTHOR_DATE", "@" <> show c.time <> " +0000"), ("GIT_COMMITTER_DATE", "@" <> show c.time <> " +0000")]
        result <-
            git indexEnv ["read-tree", sha c.treeOf] Nothing >>= \case
                Left e -> pure $ Left e
                Right _ ->
                    foldM
                        ( \acc f -> case acc of
                            Left e -> pure $ Left e
                            Right () ->
                                git [] ["hash-object", "-w", "--stdin"] (Just f.bytes) >>= \case
                                    Left e -> pure $ Left e
                                    Right blob ->
                                        void
                                            <$> git
                                                indexEnv
                                                [ "update-index"
                                                , "--add"
                                                , "--cacheinfo"
                                                , (if f.executable then "100755" else "100644") <> "," <> T.unpack (T.strip blob) <> "," <> T.unpack f.path
                                                ]
                                                Nothing
                        )
                        (Right ())
                        c.files
                        >>= \case
                            Left e -> pure $ Left e
                            Right () ->
                                git indexEnv ["write-tree"] Nothing >>= \case
                                    Left e -> pure $ Left e
                                    Right tree ->
                                        (>>= shaText . T.strip)
                                            <$> git dated ["commit-tree", "-p", sha c.parent, "-m", T.unpack c.message, T.unpack (T.strip tree)] Nothing
        _ <- try @IOException $ removeIfThere c.scratchIndex
        pure result
    FetchBranch remote branch ->
        liftIO $
            runGitWith withheld [] (Just repo) ["fetch", "-q", T.unpack remote, "refs/heads/" <> T.unpack branch.unBranchName] Nothing <&&> \case
                (ExitSuccess, _) -> Right ()
                (ExitFailure code, _) -> Left $ GitFailed code "fetch"
    PushBranch _ | pushes == PushesRefused -> pure $ Left $ GitFailed 1 "dry run: no push is sent"
    PushBranch p ->
        liftIO $
            runGitWith withheld (maybe [] gitAuthEnvironment p.auth) (Just repo) ["push", T.unpack p.remote, sha p.commit <> ":refs/heads/" <> T.unpack p.branch.unBranchName] Nothing <&&> \case
                (ExitSuccess, _) -> Right ()
                (ExitFailure code, _) -> Left $ GitFailed code "push"
  where
    removeIfThere = Directory.removeFile


-- | Run git (in a repository, when given) with extra variables and the
-- given input; the withheld variables are dropped and prompts are off.
-- Its exit code and stdout; stderr's last line goes into a failure.
runGitWith :: [EnvVar] -> [(String, String)] -> Maybe FilePath -> [String] -> Maybe ByteString -> IO (Either GitFailure (ExitCode, LBS.ByteString))
runGitWith withheld extra dir args input = do
    env <- getEnvironment
    let names = "GIT_TERMINAL_PROMPT" : map fst extra <> map (T.unpack . (.unEnvVar)) withheld
        kept = filter ((`notElem` names) . fst) env
        stdin' = maybe nullStream (byteStringInput . LBS.fromStrict) input
    result <-
        try $
            readProcess . setStdin stdin' . setEnv (("GIT_TERMINAL_PROMPT", "0") : extra <> kept) $
                proc "git" (maybe [] (\d -> ["-C", d]) dir <> args)
    pure $ case result of
        Left (e :: IOException) -> Left $ GitUnavailable $ describeIOProblem (ioProblem e)
        Right (ExitFailure code, _, err) | code /= 1 -> Left $ GitFailed code $ lastLine err
        Right (code, out, _) -> Right (code, out)
  where
    lastLine out = case reverse $ filter (not . T.null) $ T.lines $ text out of
        line : _ -> line
        [] -> "(no message)"


-- | Map the answer of a run that started.
(<&&>) :: IO (Either GitFailure (ExitCode, LBS.ByteString)) -> ((ExitCode, LBS.ByteString) -> Either GitFailure a) -> IO (Either GitFailure a)
run <&&> f = (>>= f) <$> run


oneSha :: LBS.ByteString -> Either GitFailure Sha
oneSha = shaText . T.strip . text


shaText :: Text -> Either GitFailure Sha
shaText raw = either (const $ Left $ GitOutputUnexpected raw) Right $ mkSha raw


sha :: Sha -> String
sha = T.unpack . renderSha


text :: LBS.ByteString -> Text
text = TE.decodeUtf8With TE.lenientDecode . LBS.toStrict
