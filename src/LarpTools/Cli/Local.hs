{- | The commands that use no forge: @log removal@ (a play log's device
removals), @shader info@ (what a revision's translator makes of shader
programs) and @mutate@ (a mutation plan).
-}
module LarpTools.Cli.Local
    ( logGroup
    , shaderGroup
    , mutateCommand
    ) where

import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import Numeric.Natural (Natural)
import System.Console.CmdArgs.Explicit (flagBool)

import LarpTools.Cli.Internal.Node (Node, Spec (..), group, leaf)
import LarpTools.Cli.Internal.Value
    ( coreChoice
    , filePath
    , need
    , nonEmptyText
    , positional
    , positiveNumber
    , programHash
    , seconds
    , settingsSpec
    , valued
    )
import LarpTools.Cli.Types (Command (..), Common (..), LogRemovalOptions (..), MutateOptions (..), ShaderInfoOptions (..))
import LarpTools.Cpu.CoreChoice (CoreChoice)
import LarpTools.Shader.ProgramHash (ProgramHash)
import LarpTools.Shader.Selection (Selection (..))
import LarpTools.Shader.Settings (SettingsSpec, noOverrides)


-- | @log@: removal.
logGroup :: Node
logGroup = group "log" "Read larp's play.log: removal" "give a log command (removal)" [logRemoval]


-- | @shader@: info.
shaderGroup :: Node
shaderGroup = group "shader" "The title's shader programs as a larp revision translates them: info" "give a shader command (info)" [shaderInfo]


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


-- | @mutate@: a mutation plan, run.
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
