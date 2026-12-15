{- | The command line: a table of argument lists and the commands they
parse to, help and version at every level, the refusals of each validated
flag and argument, a round trip from generated commands to arguments
and back, and two laws (docs/agents/cli.md) over every command the program's
help lists, read through 'parseArgs': a command that writes to the forge
takes @--dry-run@, and a command's help says what its exit codes mean.
-}
module LarpTools.CliTest
    ( tests
    ) where

import Control.Monad (forM_)
import Data.Char (isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Time (UTCTime (..), fromGregorian, secondsToDiffTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import GHC.Stack (HasCallStack)
import Hedgehog (Gen, forAll, property, (===))
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit (assertFailure, testCase, (@?=))
import Test.Tasty.Hedgehog (testProperty)

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import LarpTools.Assert (assertContains, assertLeft, lawCase)
import LarpTools.Cli (parseArgs, parseTime)
import LarpTools.Cli.Types
    ( Command (..)
    , CommentOptions (..)
    , Common (Common)
    , DoctorScope (..)
    , FetchBaseOptions (..)
    , Invocation (Invocation)
    , LogRemovalOptions (..)
    , MutateOptions (MutateOptions)
    , PackageAction (..)
    , Parsed (..)
    , PublishOptions (..)
    , PullOpenOptions (..)
    , PullReadyOptions (..)
    , ReleaseAction (..)
    , ReleaseOptions (..)
    , ReviewDismissOptions (..)
    , ReviewPostOptions (..)
    , ReviewRequestOptions (..)
    , ShaderInfoOptions (ShaderInfoOptions)
    , WatchOptions (..)
    , WatchWait (..)
    )

-- (qualified, so its fields are in scope for record dots without clashing)
import LarpTools.Cli.Types qualified as Cli
import LarpTools.Colour.Choice (ColourChoice (..), renderColourChoice)
import LarpTools.Cpu.CoreChoice (CoreChoice (..), parseCpuSet, renderCoreChoice)
import LarpTools.Forge.Package (PackageVersion (..))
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
    , renderRepoRef
    , renderSha
    , renderShaPrefix
    )
import LarpTools.Log (Verbosity (..))
import LarpTools.Publish.PlayList (mkStamp, renderStamp, stampAt)
import LarpTools.Publish.Step (Step (..))
import LarpTools.Publish.Tester (TesterName, parseTesterName, testerNameText)
import LarpTools.Release.AssetKind (AssetKind (..))
import LarpTools.Shader.ProgramHash (ProgramHash, mkProgramHash, renderProgramHash)
import LarpTools.Shader.Selection (Selection (..))
import LarpTools.Shader.Settings (SettingsSpec (..), Vendor (..), Wave (..), noOverrides, renderSettingsSpec)
import LarpTools.Watch.Wake (Wake (..), renderWake)


tests :: TestTree
tests =
    testGroup
        "Cli"
        [ testGroup "parse table" $ map parsesTo table
        , testGroup "help and version" helpTests
        , testGroup "refusals" refusals
        , testProperty "a command rendered as arguments parses back to itself" $ property $ do
            invocation <- forAll invocations
            parseArgs (render invocation) === Right (Run $ toInvocation invocation)
        , testCase "times with Z and with an offset" $ do
            parseTime "2026-12-08T11:05:00+01:00" @?= parseTime "2026-12-08T10:05:00Z"
            isJust (parseTime "2026-12-08T10:05:00Z") @?= True
            parseTime "2026-12-08" @?= Nothing
        , testCase "no command, an unknown one and an ambiguous one are usage errors" $
            mapM_ (assertLeft . parseArgs) [[], ["bogus"], ["re"], ["--verbose", "doctor"]]
        , testGroup "laws" lawTests
        ]


-- | The laws over every command the program's help lists, each command
-- its own case, with a positive control per check. A writer's dry run is
-- its parse-table row with @--dry-run@ added, parsed; its help is what
-- @--help@ prints.
lawTests :: [TestTree]
lawTests =
    [ testCase "every command has a row in the parse table" $
        [unwords path | path <- programCommands, path `notElem` map fst tableRows] @?= []
    , testCase "the help's command lists are read, groups opened (positive control)" $ do
        commandWords "t [COMMAND] ... [OPTIONS]\n  Tools.\n\nCommands:\n  post   Post it, at length\n         and on.\n  list   List them\n\nCommon flags:\n  -v --verbose  Log\n"
            @?= ["post", "list"]
        commandWords "t post [OPTIONS]\n  Post it.\n\nCommon flags:\n  -v --verbose  Log\n" @?= []
        take 3 programCommands @?= [["doctor"], ["watch"], ["review", "post"]]
    , testGroup
        "a command that writes to the forge takes --dry-run"
        [ lawCase (unwords path) (lookup path knownWithoutDryRun) $ pure $ dryRunProblems parses writes argv
        | (path, (argv, writes)) <- tableRows
        ]
    , testCase "a writer without --dry-run is found; a reader, and a writer with it, pass" $ do
        let parses' argv = argv `elem` [["post", "7"], ["list"], ["rm", "v"], ["rm", "v", "--dry-run"]]
        [(argv, dryRunProblems parses' writes argv) | (argv, writes) <- [(["post", "7"], True), (["list"], False), (["rm", "v"], True)]]
            @?= [(["post", "7"], ["writes to the forge but takes no --dry-run"]), (["list"], []), (["rm", "v"], [])]
    , testCase "every command's help offers --color with its three values" $
        [path | path <- programCommands, not $ maybe False ("--color=auto|always|never" `T.isInfixOf`) (helpOf path)] @?= []
    , testCase "--color takes auto, always or never and says so" $
        either (Just . T.pack) (const Nothing) (parseArgs ["doctor", "--color=sometimes"])
            @?= Just "doctor: --color: auto, always or never, not sometimes"
    , testGroup
        "a command's help says what its exit codes mean"
        [ lawCase (unwords path) (lookup path knownWithoutExits) $ pure $ exitProblems (helpOf . (init path <>) . pure) (fromMaybe "" $ helpOf path)
        | path <- programCommands
        ]
    , testCase "help without exit codes, or pointing at a sibling without them, is found; codes, or a sibling with them, pass" $ do
        let siblings = \case
                "create" -> Just "Create it. Exits: 1 a read failed, 3 refused"
                "verify" -> Just "Read it back."
                _ -> Nothing
        exitProblems siblings "Check the config. Reports a challenge." @?= ["its help gives no exit codes (\"Exits: N meaning, ...\")"]
        exitProblems siblings "Do it. Exits: 2 usage, 3 refused" @?= []
        exitProblems siblings "Do it. Exits: when it fails" @?= ["its help gives no exit codes (\"Exits: N meaning, ...\")"]
        exitProblems siblings "Update it. Exits as create" @?= []
        exitProblems siblings "Update it. Exits as verify" @?= ["its help says it exits as verify, whose help gives no exit codes"]
        exitProblems siblings "Update it. Exits as nothing" @?= ["its help says it exits as nothing, which is no command beside it"]
    ]
  where
    parses argv = either (const False) isRun $ parseArgs argv
    isRun = \case
        Run _ -> True
        ShowText _ -> False
    -- Each listed command's first row in the parse table, and whether it
    -- writes.
    tableRows =
        [ (path, (argv, writes))
        | path <- programCommands
        , (argv, writes) <- take 1 [(argv, writes) | (argv, expected) <- table, let (path', writes) = forgeWriter expected.command, path' == path]
        ]


-- | The commands that write to the forge and take no @--dry-run@ yet,
-- and why.
knownWithoutDryRun :: [([String], String)]
knownWithoutDryRun =
    [ (["release", "create"], "release create sends at once")
    , (["release", "update"], "release update sends at once")
    ]


-- | The commands whose help gives no exit codes yet, and why.
knownWithoutExits :: [([String], String)]
knownWithoutExits =
    [ (["doctor"], "doctor's help names no exit codes")
    , (["watch"], "watch's help names no exit codes")
    ]


-- | What @--help@ prints for the words, if they name a command or group.
helpOf :: [String] -> Maybe Text
helpOf path =
    either (const Nothing) Just (parseArgs $ path <> ["--help"]) >>= \case
        ShowText text -> Just $ T.pack text
        Run _ -> Nothing


-- | Every command the program's help lists, each group's help opened in
-- turn: the words that run it.
programCommands :: [[String]]
programCommands = commandsUnder []


-- | The commands under the words: each one a group's help lists, or the
-- commands of its own list when it has one.
commandsUnder :: [String] -> [[String]]
commandsUnder path =
    [ command
    | name <- commandWords $ fromMaybe "" $ helpOf path
    , let sub = path <> [name]
    , command <- case commandWords $ fromMaybe "" $ helpOf sub of
        [] -> [sub]
        _ -> commandsUnder sub
    ]


-- | The words of a help's @Commands:@ list: each line indented two
-- spaces, up to the blank line that ends the list.
commandWords :: Text -> [String]
commandWords help =
    [ T.unpack name
    | line <- takeWhile (not . T.null . T.strip) $ drop 1 $ dropWhile (/= "Commands:") $ T.lines help
    , Just rest <- [T.stripPrefix "  " line]
    , not $ " " `T.isPrefixOf` rest
    , name : _ <- [T.words rest]
    ]


-- | Why a command lacks its dry run: it writes to the forge (a post, a
-- push, a release, a deletion) and its arguments with @--dry-run@ added
-- do not parse.
dryRunProblems :: ([String] -> Bool) -> Bool -> [String] -> [Text]
dryRunProblems parses writes argv =
    ["writes to the forge but takes no --dry-run" | writes, not $ parses $ argv <> ["--dry-run"]]


-- | Why a command's help leaves its exit codes unsaid: no @Exits:@
-- followed by a code, and no @Exits as@ a command beside it whose help
-- has them. Takes the help of a command beside it by its word.
exitProblems :: (String -> Maybe Text) -> Text -> [Text]
exitProblems sibling help = case T.words help of
    ws
        | codesAfterExits ws -> []
        | Just other <- exitsAs ws -> case sibling (T.unpack other) of
            Nothing -> ["its help says it exits as " <> other <> ", which is no command beside it"]
            Just text
                | codesAfterExits (T.words text) -> []
                | otherwise -> ["its help says it exits as " <> other <> ", whose help gives no exit codes"]
        | otherwise -> ["its help gives no exit codes (\"Exits: N meaning, ...\")"]
  where
    codesAfterExits ws = or [isCode $ T.dropWhileEnd (== ',') code | ("Exits:", code) <- zip ws (drop 1 ws)]
    isCode code = not (T.null code) && T.all isDigit code
    exitsAs ws = case [other | ("Exits", "as", other) <- zip3 ws (drop 1 ws) (drop 2 ws)] of
        other : _ -> Just $ T.dropWhileEnd (`elem` (".,;" :: String)) other
        [] -> Nothing


-- | The words that run a command, and whether it writes to the forge (a
-- post, a push, a release, a deletion in the registry). Total over
-- 'Command', so a new command must say.
forgeWriter :: Command -> ([String], Bool)
forgeWriter = \case
    Doctor _ -> (["doctor"], False)
    Watch _ -> (["watch"], False)
    ReviewPost _ -> (["review", "post"], True)
    FetchBase _ -> (["fetch-base"], False)
    Release (CreateAction _) _ -> (["release", "create"], True)
    Release UpdateAction {} _ -> (["release", "update"], True)
    Release VerifyAction _ -> (["release", "verify"], False)
    PullOpen _ -> (["pr", "open"], True)
    PullReady _ -> (["pr", "ready"], True)
    CommentPost _ -> (["comment"], True)
    ReviewRequest _ -> (["review", "request"], True)
    ReviewDismiss _ -> (["review", "dismiss"], True)
    Publish _ -> (["publish"], True)
    Package PackageList -> (["package", "list"], False)
    Package (PackageRemove _ _) -> (["package", "rm"], True)
    LogRemoval _ -> (["log", "removal"], False)
    ShaderInfo _ -> (["shader", "info"], False)
    Mutate _ -> (["mutate"], False)


-- | An invocation as the table and the generator write it: the shared
-- options beside the command.
data Expected = Expected
    { configFile :: Maybe FilePath
    , selectedHost :: Maybe HostId
    , verbosity :: Verbosity
    , colour :: ColourChoice
    , command :: Command
    }
    deriving stock (Show)


-- | The invocation the parser makes.
toInvocation :: Expected -> Invocation
toInvocation e = Invocation (Common e.configFile e.selectedHost e.verbosity e.colour) e.command


-- | One row: the arguments parse to exactly this invocation.
parsesTo :: ([String], Expected) -> TestTree
parsesTo (argv, expected) =
    testCase (unwords argv) $ parseArgs argv @?= Right (Run $ toInvocation expected)


-- | Every command with representative arguments, written from the
-- behaviour of the Annotate parser this module replaced: long and short
-- flags, @--flag=value@, unique prefixes of flags and command names,
-- boolean flags given a value, and positional arguments in their order.
table :: [([String], Expected)]
table =
    [ (["doctor"], plain $ Doctor SelectedHost)
    , (["doctor", "--all-hosts"], plain $ Doctor AllHosts)
    , (["doctor", "--config", "x.toml", "--verbose", "--host", "k"], shared $ Doctor SelectedHost)
    , (["doctor", "-c", "x.toml", "-v", "-h", "k"], shared $ Doctor SelectedHost)
    , (["doctor", "--config=x.toml", "--host=k", "--verbose"], shared $ Doctor SelectedHost)
    , (["doctor", "-a", "--all-hosts=no"], plain $ Doctor SelectedHost)
    , (["doctor", "--verb", "--all"], (plain $ Doctor AllHosts) {verbosity = Verbose})
    , (["doc", "--verbose=false"], plain $ Doctor SelectedHost)
    , (["doctor", "--color=always"], (plain $ Doctor SelectedHost) {colour = ColourAlways})
    , (["doctor", "--color", "never", "-v"], (plain $ Doctor SelectedHost) {colour = ColourNever, verbosity = Verbose})
    , (["doctor", "--col=auto"], plain $ Doctor SelectedHost)
    , (["log", "removal", "p.log", "--color=always", "--json"], (plain $ LogRemoval $ LogRemovalOptions "p.log" True 30) {colour = ColourAlways})
    , (["watch"], plain $ Watch $ WatchOptions Nothing Nothing Nothing [])
    ,
        ( ["watch", "--wait", "300", "--watchlist", "w.txt", "--since", "2026-12-08T11:05:00+01:00", "1783", "12"]
        , plain $ Watch $ WatchOptions (Just $ WatchWait 300 WakeDecisions) (Just "w.txt") (Just $ at "2026-12-08T10:05:00Z") [ForgeNumber 1783, ForgeNumber 12]
        )
    , (["watch", "-s", "2026-12-08T10:05:00Z", "--wait=1", "7"], plain $ Watch $ WatchOptions (Just $ WatchWait 1 WakeDecisions) Nothing (Just $ at "2026-12-08T10:05:00Z") [ForgeNumber 7])
    , (["watch", "--wake", "all", "--wait", "60"], plain $ Watch $ WatchOptions (Just $ WatchWait 60 WakeAll) Nothing Nothing [])
    , (["watch", "--wait", "60", "--wake=ours"], plain $ Watch $ WatchOptions (Just $ WatchWait 60 WakeOurs) Nothing Nothing [])
    , (["watch", "--wait", "60", "--wake", "decisions"], plain $ Watch $ WatchOptions (Just $ WatchWait 60 WakeDecisions) Nothing Nothing [])
    , (["watch", "-v", "--", "5"], (plain $ Watch $ WatchOptions Nothing Nothing Nothing [ForgeNumber 5]) {verbosity = Verbose})
    ,
        ( ["review", "post", "--seen-after", "2026-12-08T10:05:00Z", "--dry-run", "--allow", "a.log", "7", "APPROVE", "abcdef1", "body.md", "c.json"]
        , plain $ ReviewPost $ ReviewPostOptions (ForgeNumber 7) Approve (prefix "abcdef1") "body.md" (Just "c.json") (Just $ at "2026-12-08T10:05:00Z") True (Just "a.log")
        )
    , (["review", "post", "7", "COMMENT", "abcdef1", "body.md"], plain $ ReviewPost $ ReviewPostOptions (ForgeNumber 7) Comment (prefix "abcdef1") "body.md" Nothing Nothing False Nothing)
    ,
        ( ["review", "post", "-s", "2026-12-08T11:05:00+01:00", "-d", "12", "REQUEST_CHANGES", sha, "b.md", "c.json", "--host", "k"]
        , (plain $ ReviewPost $ ReviewPostOptions (ForgeNumber 12) RequestChanges (prefix sha) "b.md" (Just "c.json") (Just $ at "2026-12-08T10:05:00Z") True Nothing) {selectedHost = Just $ HostId "k"}
        )
    , (["rev", "po", "--dry-run=no", "7", "COMMENT", "abcdef1", "body.md"], plain $ ReviewPost $ ReviewPostOptions (ForgeNumber 7) Comment (prefix "abcdef1") "body.md" Nothing Nothing False Nothing)
    ,
        ( ["fetch-base", "--into", "/tmp/x", "--only", "update", "--upstream", "o/u", "--host", "k", "v1.3.1-linux-rc.3"]
        , (plain $ FetchBase $ FetchBaseOptions (Tag "v1.3.1-linux-rc.3") "/tmp/x" (UpdateZip :| []) (Just $ repo "o/u")) {selectedHost = Just $ HostId "k"}
        )
    , (["fetch-base", "--into", "d", "v1"], plain $ FetchBase $ FetchBaseOptions (Tag "v1") "d" (FullZip :| [UpdateZip]) Nothing)
    , (["fetch-base", "v1", "--only=full", "--into=d"], plain $ FetchBase $ FetchBaseOptions (Tag "v1") "d" (FullZip :| []) Nothing)
    ,
        ( ["release", "create", "--target", "play-1", "--fork", "o/f"] <> releaseFlags
        , plain $ Release (CreateAction $ BranchName "play-1") releaseOptions {forkGuard = Just $ repo "o/f"}
        )
    ,
        ( ["release", "update", "--target", "play-1", "--repo", "/r", "--release-id", "482"] <> releaseFlags
        , plain $ Release (UpdateAction (BranchName "play-1") "/r" (Just $ ReleaseId 482)) releaseOptions
        )
    , (["release", "update", "--repo=/r", "--target=p"] <> releaseFlags, plain $ Release (UpdateAction (BranchName "p") "/r" Nothing) releaseOptions)
    , (["release", "verify"] <> releaseFlags, plain $ Release VerifyAction releaseOptions)
    , (["rel", "ver", "--fork", "o/f", "-v"] <> releaseFlags, (plain $ Release VerifyAction releaseOptions {forkGuard = Just $ repo "o/f"}) {verbosity = Verbose})
    ,
        ( ["pr", "open", "--head", "me/topic", "--base", "main", "--title", "Fix it", "--body", "b.md", "--commit", sha, "--draft", "--dry-run"]
        , plain $ PullOpen $ PullOpenOptions (BranchName "me/topic") (full sha) (BranchName "main") "Fix it" "b.md" True True
        )
    , (["pr", "open", "--head", "h", "--base", "main", "--title", "T", "--body", "b.md", "--commit", sha], plain $ PullOpen $ PullOpenOptions (BranchName "h") (full sha) (BranchName "main") "T" "b.md" False False)
    , (["pr", "open", "--commit=" <> sha, "--title=-x", "--body=b", "--base=m", "--head=h", "-d"], plain $ PullOpen $ PullOpenOptions (BranchName "h") (full sha) (BranchName "m") "-x" "b" False True)
    , (["pr", "ready", "4887", "--dry-run"], plain $ PullReady $ PullReadyOptions (ForgeNumber 4887) True)
    , (["pr", "ready", "-d", "12"], plain $ PullReady $ PullReadyOptions (ForgeNumber 12) True)
    , (["pr", "ready", "12"], plain $ PullReady $ PullReadyOptions (ForgeNumber 12) False)
    ,
        ( ["comment", "--body", "c.md", "--seen-after", "2026-12-08T10:05:00Z", "--dry-run", "4021"]
        , plain $ CommentPost $ CommentOptions (ForgeNumber 4021) "c.md" (Just $ at "2026-12-08T10:05:00Z") True
        )
    , (["comment", "--body", "c.md", "4021"], plain $ CommentPost $ CommentOptions (ForgeNumber 4021) "c.md" Nothing False)
    , (["comment", "9", "-s", "2026-12-08T10:05:00Z", "-d", "--body=c"], plain $ CommentPost $ CommentOptions (ForgeNumber 9) "c" (Just $ at "2026-12-08T10:05:00Z") True)
    ,
        ( ["review", "request", "--dismissed-by-push", "12", "alice", "bob"]
        , plain $ ReviewRequest $ ReviewRequestOptions (ForgeNumber 12) (Login "alice" :| [Login "bob"]) True False
        )
    , (["review", "request", "12", "alice"], plain $ ReviewRequest $ ReviewRequestOptions (ForgeNumber 12) (Login "alice" :| []) False False)
    , (["review", "request", "--dry-run", "3", "a", "b", "c"], plain $ ReviewRequest $ ReviewRequestOptions (ForgeNumber 3) (Login "a" :| [Login "b", Login "c"]) False True)
    ,
        ( ["review", "dismiss", "--message", "m.md", "12", "6495", "--dry-run"]
        , plain $ ReviewDismiss $ ReviewDismissOptions (ForgeNumber 12) (ReviewId 6495) "m.md" True
        )
    , (["review", "dismiss", "-d", "--message=m", "3", "4", "-c", "x.toml"], (plain $ ReviewDismiss $ ReviewDismissOptions (ForgeNumber 3) (ReviewId 4) "m" True) {configFile = Just "x.toml"})
    , (["publish", "all"], plain $ Publish publishDefaults)
    ,
        ( ["publish", "--host", "gtahub", "--dry-run", "--unplayed", "--update", "--time", "20261210T053921Z", "--lead", "l.md", "--out", "o", "--play", "/p", "--list", "b.txt", "--base-zip", "z.zip", "check"]
        , (plain $ Publish publishDefaults {step = CheckStep, unplayed = True, update = True, snapshotTime = Just stamp, lead = Just "l.md", out = Just "o", play = Just "/p", list = Just "b.txt", baseZip = Just "z.zip", dryRun = True})
            { selectedHost = Just $ HostId "gtahub"
            }
        )
    , (["pub", "-d", "release"], plain $ Publish publishDefaults {step = ReleaseStep, dryRun = True})
    , (["publish", "--tester", "loop-budget", "--play", "/p", "all"], plain $ Publish publishDefaults {play = Just "/p", tester = Just $ testerName "loop-budget"})
    , (["publish", "--tester=x1", "-d", "--time", "20261210T053921Z", "upload"], plain $ Publish publishDefaults {step = UploadStep, dryRun = True, snapshotTime = Just stamp, tester = Just $ testerName "x1"})
    , (["publish", "--tester", "t", "check"], plain $ Publish publishDefaults {step = CheckStep, tester = Just $ testerName "t"})
    , (["package", "list"], plain $ Package PackageList)
    , (["package", "rm", "--dry-run", "loop-budget-daa02cce68b4"], plain $ Package $ PackageRemove (PackageVersion "loop-budget-daa02cce68b4") True)
    , (["pack", "rm", "v1", "-v"], (plain $ Package $ PackageRemove (PackageVersion "v1") False) {verbosity = Verbose})
    , (["log", "removal", "play.log"], plain $ LogRemoval $ LogRemovalOptions "play.log" False 30)
    , (["log", "removal", "--json", "--before", "60", "/x/play.log"], plain $ LogRemoval $ LogRemovalOptions "/x/play.log" True 60)
    , (["log", "rem", "--before=5", "-v", "p.log", "--json=no"], (plain $ LogRemoval $ LogRemovalOptions "p.log" False 5) {verbosity = Verbose})
    , (["shader", "info", "3b471c122be79b3e"], plain $ ShaderInfo $ ShaderInfoOptions Nothing Nothing (Programs $ programHash "3b471c122be79b3e" :| []) noOverrides False Nothing Nothing Nothing)
    ,
        ( ["shader", "info", "--rev", "user01/shader-loop-budget", "--base", "56d7c3ff", "--all", "--settings", "wave=64,vendor=amd", "--json", "--cores", "e", "--repo", "/r", "--shaders", "/s.rpf", "-c", "x.toml"]
        , (plain $ ShaderInfo $ ShaderInfoOptions (Just "user01/shader-loop-budget") (Just "56d7c3ff") AllPrograms noOverrides {specWave = Just Wave64, specVendor = Just Amd} True (Just EfficiencyCores) (Just "/r") (Just "/s.rpf")) {configFile = Just "x.toml"}
        )
    ,
        ( ["sha", "inf", "-r", "HEAD", "-b", "main", "3B471C122BE79B3E", "9146291b38ea9ce1", "--cores=0-7,16", "--all=no"]
        , plain $ ShaderInfo $ ShaderInfoOptions (Just "HEAD") (Just "main") (Programs $ programHash "3b471c122be79b3e" :| [programHash "9146291b38ea9ce1"]) noOverrides False (Just $ TheseCpus $ known "cpus" $ parseCpuSet "0-7,16") Nothing Nothing
        )
    , (["mutate", "plan.toml"], plain $ Mutate $ MutateOptions "plan.toml" Nothing Nothing Nothing False False)
    ,
        ( ["mutate", "--cores", "e", "--jobs", "3", "--timeout", "600", "--keep", "--json", "-c", "x.toml", "test/mutants/cpu.toml"]
        , (plain $ Mutate $ MutateOptions "test/mutants/cpu.toml" (Just EfficiencyCores) (Just 3) (Just 600) True True) {configFile = Just "x.toml"}
        )
    , (["mut", "-j", "2", "p.toml", "--cores=0-3"], plain $ Mutate $ MutateOptions "p.toml" (Just $ TheseCpus $ known "cpus" $ parseCpuSet "0-3") (Just 2) Nothing False False)
    ]
  where
    plain = Expected Nothing Nothing Quiet ColourAuto
    shared = Expected (Just "x.toml") (Just $ HostId "k") Verbose ColourAuto
    releaseFlags = ["--tag", "t", "--title", "T", "--body", "n.md", "--zip", "z.zip", "--commit", sha]
    releaseOptions = ReleaseOptions (Tag "t") "T" "n.md" "z.zip" (full sha) Nothing
    stamp = known "stamp" $ mkStamp "20261210T053921Z"


-- | @publish all@ with no flags.
publishDefaults :: PublishOptions
publishDefaults = PublishOptions AllSteps False False Nothing Nothing Nothing Nothing Nothing Nothing False Nothing


-- | Every mode, groups included: @--help@ and @-?@ print help and
-- @--version@ prints the version, never a usage error.
helpTests :: [TestTree]
helpTests =
    [ testCase (unwords $ path <> [flag]) $ case parseArgs (path <> [flag]) of
        Right (ShowText _) -> pure ()
        other -> assertFailure $ "expected text to print, got " <> show other
    | path <- modePaths
    , flag <- ["--help", "-?", "--version"]
    ]
        <> [ testCase "a group's help lists its commands; a command's help its flags" $ do
                forM_ [(["review"], ["post", "request", "dismiss"]), (["pr"], ["open", "ready"]), (["release"], ["create", "update", "verify"]), (["log"], ["removal"]), ([], ["doctor", "fetch-base", "log"])] $
                    \(path, words') -> do
                        text <- shown $ path <> ["--help"]
                        mapM_ (`assertContains` text) words'
                text <- shown ["release", "update", "--help"]
                mapM_ (`assertContains` text) ["--repo=DIR", "--release-id=N", "--commit=SHA"]
           , testCase "--version is the tool's name and version at every level" $
                forM_ modePaths $ \path -> do
                    text <- shown $ path <> ["--version"]
                    assertContains "larp-tools 0.1.0" text
           , testCase "help wins over a missing argument" $
                mapM_ shown [["review", "post", "--help"], ["release", "create", "--help"], ["comment", "--help"]]
           ]
  where
    shown argv = case parseArgs argv of
        Right (ShowText text) -> pure $ T.pack text
        other -> assertFailure $ unwords argv <> ": expected text to print, got " <> show other


-- | The words that lead to each mode.
modePaths :: [[String]]
modePaths =
    [ []
    , ["doctor"]
    , ["watch"]
    , ["review"]
    , ["review", "post"]
    , ["review", "request"]
    , ["review", "dismiss"]
    , ["publish"]
    , ["pr"]
    , ["pr", "open"]
    , ["pr", "ready"]
    , ["comment"]
    , ["fetch-base"]
    , ["release"]
    , ["release", "create"]
    , ["release", "update"]
    , ["release", "verify"]
    , ["log"]
    , ["log", "removal"]
    , ["shader"]
    , ["shader", "info"]
    , ["package"]
    , ["package", "list"]
    , ["package", "rm"]
    ]


-- | Each validated flag and argument refuses a bad value, naming it;
-- each row's positive control is in the table above.
refusals :: [TestTree]
refusals =
    [ refused "--wait above 0" "--wait" ["watch", "--wait", "0"]
    , refused "--wait a number" "--wait" ["watch", "--wait", "abc"]
    , refused "--wait not negative" "--wait" ["watch", "--wait", "-3"]
    , refused "--wake decisions, ours or all" "--wake" ["watch", "--wait", "60", "--wake", "any"]
    , refused "--wake only with --wait" "--wait SECS" ["watch", "--wake", "all"]
    , refused "--since a time" "--since" ["watch", "--since", "yesterday"]
    , refused "--since with a zone" "--since" ["watch", "--since", "2026-12-08T10:05:00"]
    , refused "watch N a number" "12x" ["watch", "12x"]
    , refused "watch N above 0" "0" ["watch", "0"]
    , refused "--host not empty" "--host" ["doctor", "--host", ""]
    , refused "--host with --all-hosts" "--all-hosts" ["doctor", "--all-hosts", "--host", "k"]
    , refused "a boolean flag's value" "boolean" ["doctor", "--all-hosts=maybe"]
    , refused "--config not empty" "--config" ["doctor", "--config="]
    , refused "--seen-after a time" "--seen-after" (post ["--seen-after", "not-a-time"])
    , refused "--seen-after needs a value" "--seen-after" ["review", "post", "--seen-after"]
    , refused "review post PR a number" "x7" ["review", "post", "x7", "COMMENT", "abcdef1", "body.md"]
    , refused "review post EVENT" "SHOUT" ["review", "post", "7", "SHOUT", "abcdef1", "body.md"]
    , refused "review post HEAD 7+ digits" "abcdef" ["review", "post", "7", "COMMENT", "abcdef", "body.md"]
    , refused "review post HEAD lowercase hex" "ABCDEF1" ["review", "post", "7", "COMMENT", "ABCDEF1", "body.md"]
    , refused "review post: no BODY" "usage" ["review", "post", "7", "COMMENT"]
    , refused "review post: nothing" "usage" ["review", "post"]
    , refused "review post: one argument too many" "extra" (post ["c.json", "extra"])
    , refused "--allow not empty" "--allow" (post ["--allow", ""])
    , refused "publish STEP is one of the steps" "STEP" ["publish", "everything"]
    , refused "publish needs a STEP" "usage" ["publish", "--dry-run"]
    , refused "--time is a stamp" "--time" ["publish", "--time", "2026-12-10", "all"]
    , refused "--tester is a lowercase name" "--tester" ["publish", "--tester", "Loop", "all"]
    , refused "--tester starts with a letter or digit" "--tester" ["publish", "--tester", "-x", "all"]
    , refused "--tester has no notes step" "no notes, push or release" ["publish", "--tester", "x", "notes"]
    , refused "--tester has no push step" "no notes, push or release" ["publish", "--tester", "x", "push"]
    , refused "--tester has no release step" "no notes, push or release" ["publish", "--tester", "x", "release"]
    , refused "--tester is not --unplayed" "--unplayed" ["publish", "--tester", "x", "--unplayed", "all"]
    , refused "--tester has no --update" "--update" ["publish", "--tester", "x", "--update", "check"]
    , refused "--tester has no --lead" "--lead" ["publish", "--tester", "x", "--lead", "l.md", "inputs"]
    , refused "upload needs --tester" "give --tester" ["publish", "upload"]
    , refused "package rm needs a VERSION" "usage: larp-tools package rm" ["package", "rm", "--dry-run"]
    , refused "package needs a command" "list, rm" ["package"]
    , refused "--only full or update" "--only" (fetch ["--only", "both"])
    , refused "--upstream owner/name" "--upstream" (fetch ["--upstream", "nope"])
    , refused "--into is needed" "--into" ["fetch-base", "v1"]
    , refused "fetch-base TAG is needed" "usage" ["fetch-base", "--into", "d"]
    , refused "fetch-base takes one TAG" "v2" (fetch ["v2"])
    , refused "--commit a full id (release)" "--commit" (release "verify" ["--commit", "abcdef1"])
    , refused "--commit lowercase (release)" "--commit" (release "verify" ["--commit", map succ' sha])
    , refused "--release-id above 0" "--release-id" (release "update" ["--target", "p", "--repo", "/r", "--release-id", "0"])
    , refused "--release-id a number" "--release-id" (release "update" ["--target", "p", "--repo", "/r", "--release-id", "x"])
    , refused "--fork owner/name" "--fork" (release "verify" ["--fork", "a/b/c"])
    , refused "--target is needed (create)" "--target" (release "create" [])
    , refused "--repo is needed (update)" "--repo" (release "update" ["--target", "p"])
    , refused "--target is needed (update)" "--target" (release "update" ["--repo", "/r"])
    , refused "--repo is not for create" "--repo" (release "create" ["--target", "p", "--repo", "/r"])
    , refused "--target is not for verify" "--target" (release "verify" ["--target", "p"])
    , refused "--tag is needed" "--tag" ["release", "verify", "--title", "T", "--body", "n.md", "--zip", "z.zip", "--commit", sha]
    , refused "--tag not empty" "--tag" (release "verify" ["--tag", ""])
    , refused "--commit a full id (pr open)" "--commit" (pullOpen ["--commit", "4b250ee"])
    , refused "--head is needed" "--head" ["pr", "open", "--base", "main", "--title", "T", "--body", "b.md", "--commit", sha]
    , refused "--base not empty" "--base" (pullOpen ["--base", ""])
    , refused "pr open takes no PR" "12" (pullOpen ["12"])
    , refused "--draft is not for ready" "--draft" ["pr", "ready", "12", "--draft"]
    , refused "--title is not for ready" "--title" ["pr", "ready", "12", "--title", "T"]
    , refused "pr ready PR a number" "x" ["pr", "ready", "x"]
    , refused "pr ready PR is needed" "usage" ["pr", "ready"]
    , refused "pr ready PR above 0" "0" ["pr", "ready", "0"]
    , refused "pr ready PR digits only (no parentheses)" "(7)" ["pr", "ready", "(7)"]
    , refused "pr ready PR digits only (no space)" " 7" ["pr", "ready", " 7"]
    , refused "comment N is needed" "usage" ["comment", "--body", "c.md"]
    , refused "comment --body is needed" "--body" ["comment", "4021"]
    , refused "comment takes one N" "2" ["comment", "--body", "c.md", "1", "2"]
    , refused "comment --seen-after a time" "--seen-after" ["comment", "--body", "c.md", "--seen-after", "noon", "1"]
    , refused "review request USER is needed" "usage" ["review", "request", "12"]
    , refused "review request PR a number" "x" ["review", "request", "x", "alice"]
    , refused "review request USER not a flag-like empty" "USER" ["review", "request", "12", ""]
    , refused "review dismiss --message is needed" "--message" ["review", "dismiss", "12", "6495"]
    , refused "review dismiss REVIEW-ID is needed" "usage" ["review", "dismiss", "--message", "m", "12"]
    , refused "review dismiss REVIEW-ID a number" "x" ["review", "dismiss", "--message", "m", "12", "x"]
    , refused "release alone" "release" ["release"]
    , refused "review alone" "review" ["review"]
    , refused "pr alone" "pr" ["pr"]
    , refused "release with a flag and no command" "release" ["release", "--tag", "t"]
    , refused "log alone" "log" ["log"]
    , refused "log removal PLAY_LOG is needed" "usage" ["log", "removal", "--json"]
    , refused "log removal takes one PLAY_LOG" "q.log" ["log", "removal", "p.log", "q.log"]
    , refused "--before above 0" "--before" ["log", "removal", "--before", "0", "p.log"]
    , refused "--before a number" "--before" ["log", "removal", "--before", "soon", "p.log"]
    , refused "log removal reads no config" "--config" ["log", "removal", "--config", "x.toml", "p.log"]
    , refused "log removal uses no host" "--host" ["log", "removal", "--host", "k", "p.log"]
    , refused "shader alone" "shader" ["shader"]
    , refused "shader info needs --all or a hash" "usage" ["shader", "info", "--json"]
    , refused "shader info: --all or hashes, not both" "not both" ["shader", "info", "--all", "3b471c122be79b3e"]
    , refused "shader info HASH is 16 hex digits" "HASH" ["shader", "info", "3b471c12"]
    , refused "shader info HASH is hex" "HASH" ["shader", "info", "3b471c122be79bzz"]
    , refused "--settings known keys" "--settings" ["shader", "info", "--settings", "colour=red", "--all"]
    , refused "--settings values" "wave" ["shader", "info", "--settings", "wave=48", "--all"]
    , refused "--cores auto, all, e or a list" "--cores" ["shader", "info", "--cores", "p", "--all"]
    , refused "--rev not empty" "--rev" ["shader", "info", "--rev", "", "--all"]
    , refused "shader info uses no host" "--host" ["shader", "info", "--host", "k", "--all"]
    , refused "mutate needs a PLAN" "usage: larp-tools mutate" ["mutate", "--keep"]
    , refused "mutate uses no host" "--host" ["mutate", "--host", "k", "p.toml"]
    , refused "mutate --jobs is above 0" "--jobs" ["mutate", "--jobs", "0", "p.toml"]
    , refused "mutate --timeout is a number" "--timeout" ["mutate", "--timeout", "soon", "p.toml"]
    , refused "mutate --cores is a choice" "--cores" ["mutate", "--cores", "p", "p.toml"]
    ]
  where
    post more = ["review", "post", "7", "COMMENT", "abcdef1", "body.md"] <> more
    fetch more = ["fetch-base", "--into", "d", "v1"] <> more
    release action more = ["release", action, "--tag", "t", "--title", "T", "--body", "n.md", "--zip", "z.zip", "--commit", sha] <> more
    pullOpen more = ["pr", "open", "--head", "h", "--base", "main", "--title", "T", "--body", "b.md", "--commit", sha] <> more
    succ' c = if c `elem` ['a' .. 'f'] then toEnum (fromEnum c - 32) else c


-- | The arguments are a usage error whose message names the fragment.
refused :: String -> Text -> [String] -> TestTree
refused name fragment argv = testCase name $ do
    message <- assertLeft $ parseArgs argv
    assertContains fragment $ T.pack message


-- | Generated invocations, within what the command line can say: values
-- that do not look like flags where they are positional, a host only
-- when not every host is checked.
invocations :: Gen Expected
invocations = do
    command <- commands
    configFile <- case command of
        LogRemoval _ -> pure Nothing
        _ -> Gen.maybe files
    selectedHost <- case command of
        Doctor AllHosts -> pure Nothing
        LogRemoval _ -> pure Nothing
        ShaderInfo _ -> pure Nothing
        Mutate _ -> pure Nothing
        _ -> Gen.maybe $ HostId <$> word
    verbosity <- Gen.element [Quiet, Verbose]
    colour <- Gen.element [ColourAuto, ColourAlways, ColourNever]
    pure Expected {configFile, selectedHost, verbosity, colour, command}


commands :: Gen Command
commands =
    Gen.choice
        [ Doctor <$> Gen.element [SelectedHost, AllHosts]
        , fmap Watch $
            WatchOptions
                <$> Gen.maybe (WatchWait <$> Gen.integral (Range.linear 1 100000) <*> Gen.enumBounded)
                <*> Gen.maybe files
                <*> Gen.maybe times
                <*> Gen.list (Range.linear 0 4) numbers
        , fmap ReviewPost $
            ReviewPostOptions
                <$> numbers
                <*> Gen.element [Approve, RequestChanges, Comment]
                <*> shaPrefixes
                <*> files
                <*> Gen.maybe files
                <*> Gen.maybe times
                <*> Gen.bool
                <*> Gen.maybe texts
        , fmap FetchBase $
            FetchBaseOptions . Tag
                <$> word
                <*> files
                <*> Gen.element [FullZip :| [UpdateZip], FullZip :| [], UpdateZip :| []]
                <*> Gen.maybe repos
        , Release
            <$> Gen.choice
                [ CreateAction <$> branches
                , UpdateAction <$> branches <*> files <*> Gen.maybe (ReleaseId <$> Gen.integral (Range.linear 1 100000))
                , pure VerifyAction
                ]
            <*> (ReleaseOptions . Tag <$> word <*> texts <*> files <*> files <*> shas <*> Gen.maybe repos)
        , fmap PullOpen $
            PullOpenOptions <$> branches <*> shas <*> branches <*> texts <*> files <*> Gen.bool <*> Gen.bool
        , fmap PullReady $ PullReadyOptions <$> numbers <*> Gen.bool
        , fmap CommentPost $ CommentOptions <$> numbers <*> files <*> Gen.maybe times <*> Gen.bool
        , fmap ReviewRequest $
            ReviewRequestOptions
                <$> numbers
                <*> Gen.nonEmpty (Range.linear 1 4) (Login <$> word)
                <*> Gen.bool
                <*> Gen.bool
        , fmap ReviewDismiss $
            ReviewDismissOptions <$> numbers <*> (ReviewId <$> Gen.integral (Range.linear 1 100000)) <*> files <*> Gen.bool
        , Publish
            <$> Gen.choice
                [ PublishOptions
                    <$> Gen.element [s | s <- [minBound .. maxBound], s /= UploadStep]
                    <*> Gen.bool
                    <*> Gen.bool
                    <*> Gen.maybe files
                    <*> Gen.maybe (stampAt <$> times)
                    <*> Gen.maybe files
                    <*> Gen.maybe files
                    <*> Gen.maybe files
                    <*> Gen.maybe files
                    <*> Gen.bool
                    <*> pure Nothing
                , PublishOptions
                    <$> Gen.element [CheckStep, InputsStep, PackageStep, UploadStep, AllSteps]
                    <*> pure False
                    <*> pure False
                    <*> pure Nothing
                    <*> Gen.maybe (stampAt <$> times)
                    <*> Gen.maybe files
                    <*> Gen.maybe files
                    <*> Gen.maybe files
                    <*> Gen.maybe files
                    <*> Gen.bool
                    <*> (Just <$> testerNames)
                ]
        , Package <$> Gen.choice [pure PackageList, PackageRemove . PackageVersion <$> word <*> Gen.bool]
        , fmap LogRemoval $ LogRemovalOptions <$> files <*> Gen.bool <*> Gen.integral (Range.linear 1 100000)
        , fmap ShaderInfo $
            ShaderInfoOptions
                <$> Gen.maybe word
                <*> Gen.maybe word
                <*> Gen.choice [pure AllPrograms, Programs <$> Gen.nonEmpty (Range.linear 1 4) programHashes]
                <*> ( SettingsSpec
                        <$> Gen.maybe Gen.enumBounded
                        <*> Gen.maybe Gen.enumBounded
                        <*> Gen.maybe Gen.bool
                        <*> Gen.maybe Gen.bool
                        <*> Gen.maybe Gen.bool
                        <*> Gen.maybe Gen.bool
                        <*> Gen.maybe Gen.bool
                    )
                <*> Gen.bool
                <*> Gen.maybe (Gen.choice [pure AutoCores, pure AllCores, pure EfficiencyCores, TheseCpus . known "cpus" . parseCpuSet . T.pack . show <$> Gen.int (Range.linear 0 63)])
                <*> Gen.maybe files
                <*> Gen.maybe files
        , fmap Mutate $
            MutateOptions
                <$> files
                <*> Gen.maybe (Gen.choice [pure AutoCores, pure AllCores, pure EfficiencyCores])
                <*> Gen.maybe (Gen.integral $ Range.linear 1 64)
                <*> Gen.maybe (Gen.integral $ Range.linear 1 100000)
                <*> Gen.bool
                <*> Gen.bool
        ]
  where
    numbers = ForgeNumber <$> Gen.integral (Range.linear 1 100000)
    branches = BranchName <$> word
    repos = repo . T.pack <$> ((\o n -> o <> "/" <> n) <$> name' <*> name')
    name' = Gen.string (Range.linear 1 10) Gen.alphaNum
    hex n = T.pack <$> Gen.string (Range.singleton n) (Gen.element ("0123456789abcdef" :: String))
    shas = full . T.unpack <$> (Gen.element [40, 64] >>= hex)
    shaPrefixes = prefix . T.unpack <$> (Gen.int (Range.linear 7 64) >>= hex)
    programHashes = programHash <$> hex 16
    testerNames = testerName . T.pack <$> ((:) <$> Gen.element (['a' .. 'z'] <> ['0' .. '9']) <*> Gen.string (Range.linear 0 12) (Gen.element $ ['a' .. 'z'] <> ['0' .. '9']))
    times = do
        day <- fromGregorian <$> Gen.integral (Range.linear 2000 2100) <*> Gen.int (Range.linear 1 12) <*> Gen.int (Range.linear 1 28)
        seconds <- Gen.integral $ Range.linear 0 86399
        pure $ UTCTime day $ secondsToDiffTime seconds


-- | A value safe in any position: it does not start with a dash.
word :: Gen Text
word = T.pack <$> ((:) <$> Gen.alphaNum <*> Gen.string (Range.linear 0 12) (Gen.element $ ['a' .. 'z'] <> ['0' .. '9'] <> "._-/"))


files :: Gen FilePath
files = T.unpack <$> word


-- | Free text, as a title or a privacy term: spaces, dashes, unicode.
texts :: Gen Text
texts = Gen.text (Range.linear 1 20) $ Gen.frequency [(5, Gen.alphaNum), (1, Gen.element (" -=:'\"é" :: String))]


-- | The arguments that say this invocation, flags in their long form.
render :: Expected -> [String]
render invocation = case invocation.command of
    Doctor scope -> ["doctor"] <> common <> ["--all-hosts" | scope == AllHosts]
    Watch o ->
        ["watch"]
            <> common
            <> opt "--wait" (show . (.seconds) <$> o.wait)
            <> opt "--wake" (T.unpack . renderWake . (.wake) <$> o.wait)
            <> opt "--watchlist" o.watchlistFile
            <> opt "--since" (iso8601Show <$> o.sinceTime)
            <> map number o.extra
    ReviewPost o ->
        ["review", "post"]
            <> common
            <> opt "--seen-after" (iso8601Show <$> o.seenAfter)
            <> ["--dry-run" | o.dryRun]
            <> opt "--allow" (T.unpack <$> o.allow)
            <> [number o.number, event o.event, T.unpack $ renderShaPrefix o.expectedHead, o.bodyFile]
            <> maybe [] pure o.commentsFile
    FetchBase o ->
        ["fetch-base"]
            <> common
            <> ["--into", o.into]
            <> case o.kinds of
                FullZip :| [] -> ["--only", "full"]
                UpdateZip :| [] -> ["--only", "update"]
                _ -> []
            <> opt "--upstream" (T.unpack . renderRepoRef <$> o.upstreamGuard)
            <> [T.unpack o.tag.unTag]
    Release action o ->
        ["release"]
            <> case action of
                CreateAction b -> ["create", "--target", branch b]
                UpdateAction b r i -> ["update", "--target", branch b, "--repo", r] <> opt "--release-id" (show . (.unReleaseId) <$> i)
                VerifyAction -> ["verify"]
            <> common
            <> ["--tag", T.unpack o.tag.unTag, "--title", T.unpack o.title, "--body", o.bodyFile, "--zip", o.zipFile, "--commit", T.unpack $ renderSha o.commit]
            <> opt "--fork" (T.unpack . renderRepoRef <$> o.forkGuard)
    PullOpen o ->
        ["pr", "open"]
            <> common
            <> ["--head", branch o.headBranch, "--base", branch o.base, "--title", T.unpack o.title, "--body", o.bodyFile, "--commit", T.unpack $ renderSha o.commit]
            <> ["--draft" | o.draft]
            <> ["--dry-run" | o.dryRun]
    PullReady o -> ["pr", "ready"] <> common <> ["--dry-run" | o.dryRun] <> [number o.number]
    CommentPost o ->
        ["comment"]
            <> common
            <> ["--body", o.bodyFile]
            <> opt "--seen-after" (iso8601Show <$> o.seenAfter)
            <> ["--dry-run" | o.dryRun]
            <> [number o.number]
    ReviewRequest o ->
        ["review", "request"]
            <> common
            <> ["--dismissed-by-push" | o.dismissedByPush]
            <> ["--dry-run" | o.dryRun]
            <> [number o.number]
            <> map (T.unpack . (.unLogin)) (NE.toList o.users)
    ReviewDismiss o ->
        ["review", "dismiss"]
            <> common
            <> ["--message", o.messageFile]
            <> ["--dry-run" | o.dryRun]
            <> [number o.number, show o.review.unReviewId]
    Publish o ->
        ["publish"]
            <> common
            <> ["--unplayed" | o.unplayed]
            <> ["--update" | o.update]
            <> opt "--lead" o.lead
            <> opt "--time" (T.unpack . renderStamp <$> o.snapshotTime)
            <> opt "--out" o.out
            <> opt "--play" o.play
            <> opt "--list" o.list
            <> opt "--base-zip" o.baseZip
            <> opt "--tester" (T.unpack . testerNameText <$> o.tester)
            <> ["--dry-run" | o.dryRun]
            <> [stepWord o.step]
    Package PackageList -> ["package", "list"] <> common
    Package (PackageRemove v dry) -> ["package", "rm"] <> common <> ["--dry-run" | dry] <> [T.unpack v.unPackageVersion]
    LogRemoval o -> ["log", "removal"] <> common <> ["--json" | o.json] <> ["--before", show o.beforeSeconds, o.playLog]
    ShaderInfo o ->
        ["shader", "info"]
            <> common
            <> opt "--rev" (T.unpack <$> o.rev)
            <> opt "--base" (T.unpack <$> o.base)
            <> opt "--settings" (if o.settings == noOverrides then Nothing else Just $ T.unpack $ renderSettingsSpec o.settings)
            <> ["--json" | o.json]
            <> opt "--cores" (T.unpack . renderCoreChoice <$> o.cores)
            <> opt "--repo" o.repo
            <> opt "--shaders" o.shaders
            <> case o.selection of
                AllPrograms -> ["--all"]
                Programs hs -> map (T.unpack . renderProgramHash) $ NE.toList hs
    Mutate o ->
        ["mutate"]
            <> common
            <> opt "--cores" (T.unpack . renderCoreChoice <$> o.cores)
            <> opt "--jobs" (show <$> o.jobs)
            <> opt "--timeout" (show <$> o.timeout)
            <> ["--keep" | o.keep]
            <> ["--json" | o.json]
            <> [o.planFile]
  where
    stepWord = \case
        CheckStep -> "check"
        InputsStep -> "inputs"
        PackageStep -> "package"
        NotesStep -> "notes"
        PushStep -> "push"
        ReleaseStep -> "release"
        UploadStep -> "upload"
        AllSteps -> "all"
    common =
        opt "--config" invocation.configFile
            <> opt "--host" (T.unpack . (.unHostId) <$> invocation.selectedHost)
            <> ["--verbose" | invocation.verbosity == Verbose]
            <> ["--color=" <> T.unpack (renderColourChoice invocation.colour) | invocation.colour /= ColourAuto]
    opt flag = maybe [] (\v -> [flag, v])
    number = show . (.unForgeNumber)
    branch = T.unpack . (.unBranchName)
    event = \case
        Approve -> "APPROVE"
        RequestChanges -> "REQUEST_CHANGES"
        Comment -> "COMMENT"


-- | Test values the parser's own types build; a bad literal fails the test.
known :: (HasCallStack, Show e) => String -> Either e a -> a
known what = either (\e -> error $ what <> ": " <> show e) id


at :: (HasCallStack) => String -> UTCTime
at raw = fromMaybe (error $ "not a time: " <> raw) $ parseTime raw


full :: (HasCallStack) => String -> Sha
full = known "sha" . mkSha . T.pack


prefix :: (HasCallStack) => String -> ShaPrefix
prefix = known "sha prefix" . mkShaPrefix . T.pack


testerName :: (HasCallStack) => Text -> TesterName
testerName = known "tester" . parseTesterName


programHash :: (HasCallStack) => Text -> ProgramHash
programHash = known "program hash" . mkProgramHash


repo :: (HasCallStack) => Text -> RepoRef
repo = known "repo" . parseRepoRef


sha :: String
sha = "4b250ee1167782a43c786007a7c2f1b1d223764e"
