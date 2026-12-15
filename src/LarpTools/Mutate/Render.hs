{- | @mutate@'s output: a table for a person or an agent (at most 80
columns of printable ASCII), then what went wrong with each mutant that
was not killed; and the whole outcome as JSON.
-}
module LarpTools.Mutate.Render
    ( renderMutateOutcome
    , mutateOutcomeJson
    ) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Cpu (describePlacement)
import LarpTools.Mutate.Plan
    ( Argv (..)
    , Expect (..)
    , Mutant (..)
    , Refusal (..)
    , TestName (..)
    , describeRefusal
    , renderArgv
    , renderMutantId
    , sourcePath
    )
import LarpTools.Mutate.Verdict
    ( MutantResult (..)
    , Outcome (..)
    , Report (..)
    , Step (..)
    , StepExit (..)
    , StepRecord (..)
    , StepResult (..)
    , Verdict (..)
    , outcomeExitCode
    , renderStepKind
    , renderVerdict
    , verdictKilled
    , verdictsExitCode
    )
import LarpTools.Styled (Emphasis (..), Styled, emphasise, justifyLeftStyled, plain, styledLines)
import LarpTools.Terminal (fitLine)


-- | The outcome as text, every line at most 80 columns of printable
-- ASCII; each verdict marked, a kill as a pass and the rest as failures.
renderMutateOutcome :: Outcome -> Styled
renderMutateOutcome outcome = styledLines $ concatMap fitLine $ case outcome of
    PlanRefused refused ->
        "mutate: the plan is refused; nothing ran (exit 2)"
            : concat [map plain $ wrap "" (describeRefusal m r) | (m, r) <- refused]
    BaselineBroke kept record ->
        [ "mutate: the baseline " <> emphasise Failure "FAILED" <> plain (" at its " <> renderStepKind record.step.kind <> " step, so no mutant ran (exit 3)")
        , plain $ "  " <> renderArgv record.step.argv <> ": " <> describeExit record.result.exit
        ]
            <> map (plain . ("  | " <>)) record.result.outputTail
            <> [ "  the unmutated copy must pass first: fix the commands or the tests, then run again"
               , plain $ case kept of
                    Just _ -> "  log: " <> T.pack record.result.logFile
                    Nothing -> "  (--keep keeps the copy and its logs)"
               ]
    Ran report -> reportLines report


reportLines :: Report -> [Styled]
reportLines r =
    map
        plain
        [ "mutate: " <> T.pack r.folder <> " (" <> (if r.gitCopies then "git worktrees" else "plain copies") <> ")"
        , "where: " <> describePlacement r.placement
        , "baseline passed in " <> secs r.baselineSeconds <> " s; " <> T.pack (show r.jobs) <> " at a time, at most " <> T.pack (show r.timeout) <> " s each"
        ]
        <> ["no build command: a mutant that does not compile counts as killed" | not r.hasBuild]
        <> [""]
        <> [row "ID" "RESULT" "SECS" "FILE"]
        <> map resultRow r.results
        <> concatMap details r.results
        <> [ ""
           , plain $ summary r.results
           ]
        <> maybe [] (\dir -> [plain $ "kept: copies and logs in " <> T.pack dir <> " (remove worktrees with git worktree remove)"]) r.kept
  where
    resultRow m =
        row
            (renderMutantId m.mutant.mutantId)
            (verdictStyled m.verdict)
            (secs m.seconds)
            (T.pack $ sourcePath m.mutant.file)
    details m = case m.verdict of
        Killed -> []
        verdict ->
            ["", plain (renderMutantId m.mutant.mutantId <> " ") <> verdictStyled verdict <> plain (": " <> why verdict m)]
                <> map plain (edit m.mutant)
                <> map
                    plain
                    ( case verdict of
                        Survived -> []
                        _ -> maybe [] (map ("  | " <>) . (.result.outputTail)) m.decidedBy
                    )
                <> case (r.kept, m.decidedBy) of
                    (Just _, Just record) -> [plain $ "  log: " <> T.pack record.result.logFile]
                    _ -> []
    why verdict m = case verdict of
        Survived -> case m.mutant.expect of
            ExpectKilled -> "the tests passed with this edit: add a test that fails on it"
            ExpectTestFails (TestName n) -> "the test " <> n <> " passed with this edit: make it fail on it"
        NoCompile -> "the build failed, so no test ran: pick an edit that compiles"
        StepTimedOut kind -> "the " <> renderStepKind kind <> " step ran past " <> T.pack (show r.timeout) <> " s (--timeout)"
        Broken reason -> reason
        Refused refusal -> describeRefusal m.mutant refusal
        Killed -> "killed"
    edit m = ["  from: " <> firstLine m.from, "  to:   " <> firstLine m.to]
    firstLine t = case T.lines t of
        [one] -> one
        l : _ -> l <> " ..."
        [] -> ""


-- | A verdict as the table and the details name it, marked: a kill as a
-- pass, anything else as a failure.
verdictStyled :: Verdict -> Styled
verdictStyled verdict = emphasise (if verdictKilled verdict then Success else Failure) $ renderVerdict verdict


-- | ID (24), result (10), seconds (6, right), file (the rest).
row :: Text -> Styled -> Text -> Text -> Styled
row ident result seconds file =
    plain (T.justifyLeft 24 ' ' ident <> "  ")
        <> justifyLeftStyled 10 result
        <> plain ("  " <> T.justifyRight 6 ' ' seconds <> "  " <> fitPath (80 - 46) file)
  where
    fitPath n p
        | T.length p <= n = p
        | otherwise = "..." <> T.takeEnd (n - 3) p


summary :: [MutantResult] -> Text
summary results =
    T.intercalate ", " $
        (T.pack (show $ length results) <> " mutants: " <> count Killed <> " killed")
            : [ T.pack (show n) <> " " <> word
              | (n, word) <-
                    [ (length [() | Survived <- verdicts], "survived")
                    , (length [() | NoCompile <- verdicts], "did not compile")
                    , (length [() | StepTimedOut _ <- verdicts], "timed out")
                    , (length [() | Broken _ <- verdicts], "broken")
                    ]
              , n > 0
              ]
                <> ["exit " <> T.pack (show $ verdictsExitCode verdicts)]
  where
    verdicts = map (.verdict) results
    count v = T.pack $ show $ length $ filter (== v) verdicts


describeExit :: StepExit -> Text
describeExit = \case
    Exited code -> "exit " <> T.pack (show code)
    TimedOut -> "ran past the time limit"
    CouldNotStart why -> "could not start: " <> why


secs :: Double -> Text
secs s = T.pack $ show (round s :: Integer)


-- | A long message over several lines, under the first's indent.
wrap :: Text -> Text -> [Text]
wrap indent = go . T.words
  where
    go [] = []
    go ws = let (line, rest) = takeLine (T.length indent) [] ws in (indent <> T.unwords line) : go rest
    takeLine _ acc [] = (reverse acc, [])
    takeLine n acc (w : ws)
        | null acc || n + 1 + T.length w <= 78 = takeLine (n + 1 + T.length w) (w : acc) ws
        | otherwise = (reverse acc, w : ws)


-- | The whole outcome.
mutateOutcomeJson :: Outcome -> Value
mutateOutcomeJson outcome = case outcome of
    PlanRefused refused ->
        object
            [ "outcome" .= ("plan-refused" :: Text)
            , "exit" .= outcomeExitCode outcome
            , "refused" .= [object ["id" .= renderMutantId m.mutantId, "file" .= sourcePath m.file, "why" .= refusalWord r, "count" .= fromCount r, "message" .= describeRefusal m r] | (m, r) <- refused]
            ]
    BaselineBroke kept record ->
        object
            [ "outcome" .= ("baseline-failed" :: Text)
            , "exit" .= outcomeExitCode outcome
            , "kept" .= kept
            , "step" .= recordJson kept record
            ]
    Ran r ->
        object
            [ "outcome" .= ("ran" :: Text)
            , "exit" .= outcomeExitCode outcome
            , "folder" .= r.folder
            , "copies" .= (if r.gitCopies then "git-worktree" else "plain" :: Text)
            , "placement" .= describePlacement r.placement
            , "jobs" .= r.jobs
            , "timeout_seconds" .= r.timeout
            , "baseline_seconds" .= hundredths r.baselineSeconds
            , "has_build" .= r.hasBuild
            , "kept" .= r.kept
            , "mutants" .= map (resultJson r.kept) r.results
            ]
  where
    resultJson kept m =
        object
            [ "id" .= renderMutantId m.mutant.mutantId
            , "file" .= sourcePath m.mutant.file
            , "verdict" .= verdictWord m.verdict
            , "detail" .= verdictDetail m.verdict
            , "expect" .= case m.mutant.expect of
                ExpectKilled -> "killed"
                ExpectTestFails (TestName n) -> "test " <> n
            , "seconds" .= hundredths m.seconds
            , "step" .= fmap (recordJson kept) m.decidedBy
            ]
    recordJson kept record =
        object
            [ "kind" .= renderStepKind record.step.kind
            , "argv" .= (record.step.argv.program : record.step.argv.args)
            , "exit" .= case record.result.exit of
                Exited code -> Just code
                _ -> Nothing
            , "timed_out" .= (record.result.exit == TimedOut)
            , "could_not_start" .= case record.result.exit of
                CouldNotStart why -> Just why
                _ -> Nothing
            , "seconds" .= hundredths record.result.seconds
            , "tail" .= record.result.outputTail
            , "log" .= (record.result.logFile <$ kept)
            ]
    hundredths s = fromIntegral (round (s * 100) :: Integer) / (100 :: Double)
    verdictWord = \case
        Killed -> "killed" :: Text
        Survived -> "survived"
        NoCompile -> "no-compile"
        StepTimedOut _ -> "timed-out"
        Refused _ -> "refused"
        Broken _ -> "broken"
    verdictDetail = \case
        StepTimedOut kind -> Just $ renderStepKind kind
        Broken why -> Just why
        _ -> Nothing
    refusalWord = \case
        FileMissing -> "file-missing" :: Text
        Unreadable _ -> "unreadable"
        NotText -> "not-text"
        FromCount _ -> "from-count"
    fromCount = \case
        FromCount n -> Just n
        _ -> Nothing
