{- | A mutation plan, read from TOML into closed types: the folder to
mutate, the commands that set up, build and test a copy of it, and the
mutants, each one exact edit of one file. Everything here is pure: the
plan's text is parsed and checked as a whole (every problem is named, not
only the first), and a mutant is applied to a file's text or refused.

@
folder = "../.."                      # from the plan file's folder
setup = [["hpack"]]                   # optional; each an argv
build = ["cabal", "build", "--enable-tests"]   # optional
test = ["cabal", "test"]
test-one = ["cabal", "test", "--test-option=-p", "--test-option={test}"]

[[mutant]]
id = "M1"
file = "src/LarpTools/Cpu.hs"
from = "GameRuns -> efficiency ForTheGame"
to = "GameRuns -> everything ForTheGame"
expect = { test = "auto: efficiency cores" }   # optional; default "killed"
@
-}
module LarpTools.Mutate.Plan
    ( -- * The plan
      Plan (..)
    , parsePlan
    , planFolder
    , Argv (..)
    , renderArgv
    , TestTemplate
    , renderTestTemplate
    , namedTestArgv
    , MutantId
    , mkMutantId
    , renderMutantId
    , SourcePath
    , mkSourcePath
    , sourcePath
    , Mutant (..)
    , Expect (..)
    , TestName (..)

      -- * Applying a mutant
    , Refusal (..)
    , describeRefusal
    , applyMutant
    , occurrences
    ) where

import Data.ByteString (ByteString)
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import System.FilePath (isAbsolute, joinPath, splitDirectories, takeDirectory, (</>))
import Toml (Result (..), decode)
import Toml.Schema
    ( FromValue (..)
    , Matcher
    , ParseTable
    , Value' (..)
    , listOf
    , optKeyOf
    , parseTableFromValue
    , reqKey
    , reqKeyOf
    )

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE


-- | A checked plan.
data Plan = Plan
    { folder :: FilePath
    -- ^ The folder to mutate, as written: relative to the plan file's
    -- folder, or absolute.
    , setup :: [Argv]
    -- ^ Run in each copy, in order, after its edit and before the build.
    , build :: Maybe Argv
    -- ^ Without one, a mutant that does not compile fails the tests and
    -- counts as killed.
    , test :: Argv
    , testOne :: Maybe TestTemplate
    -- ^ Runs one named test, for mutants that expect one to fail.
    , mutants :: NonEmpty Mutant
    }
    deriving stock (Eq, Show)


-- | A program and its arguments, run without a shell.
data Argv = Argv
    { program :: Text
    , args :: [Text]
    }
    deriving stock (Eq, Show)


-- | As a person would type it (arguments with spaces quoted).
renderArgv :: Argv -> Text
renderArgv a = T.unwords $ map quote $ a.program : a.args
  where
    quote t
        | T.null t || T.any (`elem` (" \t\"'" :: String)) t = "'" <> t <> "'"
        | otherwise = t


-- | An argv with @{test}@ in at least one of its words.
newtype TestTemplate = TestTemplate Argv
    deriving stock (Eq, Show)


renderTestTemplate :: TestTemplate -> Text
renderTestTemplate (TestTemplate a) = renderArgv a


-- | The template with the test's name in place of every @{test}@.
namedTestArgv :: TestTemplate -> TestName -> Argv
namedTestArgv (TestTemplate a) (TestName name) = Argv {program = fill a.program, args = map fill a.args}
  where
    fill = T.replace "{test}" name


-- | A mutant's name: 1 to 24 of letters, digits, @.@, @_@ and @-@ (it
-- names the mutant's copy and log files).
newtype MutantId = MutantId Text
    deriving stock (Eq, Ord, Show)


mkMutantId :: Text -> Either Text MutantId
mkMutantId raw
    | T.null raw = Left "an id must not be empty"
    | T.length raw > 24 = Left $ "the id " <> raw <> " is longer than 24 characters: shorten it"
    | T.all ok raw = Right $ MutantId raw
    | otherwise = Left $ "the id " <> raw <> " may hold only letters, digits, '.', '_' and '-'"
  where
    ok c = isAsciiUpper c || isAsciiLower c || isDigit c || c `elem` ['.', '_', '-']


renderMutantId :: MutantId -> Text
renderMutantId (MutantId t) = t


-- | A file inside the folder: relative, without @..@, not empty.
newtype SourcePath = SourcePath FilePath
    deriving stock (Eq, Ord, Show)


mkSourcePath :: Text -> Either Text SourcePath
mkSourcePath raw
    | T.null raw = Left "file must not be empty"
    | isAbsolute path = Left $ "file " <> raw <> " is absolute: give it relative to the plan's folder"
    | ".." `elem` parts = Left $ "file " <> raw <> " climbs out with '..': give it inside the plan's folder"
    | null parts = Left $ "file " <> raw <> " names no file"
    | otherwise = Right $ SourcePath $ joinPath parts
  where
    path = T.unpack raw
    parts = filter (/= ".") $ splitDirectories path


sourcePath :: SourcePath -> FilePath
sourcePath (SourcePath p) = p


-- | One edit: @from@, which must occur exactly once in the file, becomes
-- @to@.
data Mutant = Mutant
    { mutantId :: MutantId
    , file :: SourcePath
    , from :: Text
    , to :: Text
    , expect :: Expect
    }
    deriving stock (Eq, Show)


-- | What must kill a mutant.
data Expect
    = -- | The test command fails.
      ExpectKilled
    | -- | This test fails, run alone through @test-one@.
      ExpectTestFails TestName
    deriving stock (Eq, Show)


newtype TestName = TestName {unTestName :: Text}
    deriving stock (Eq, Show)


-- | Decode and check a plan's text: every problem, each naming its place.
parsePlan :: Text -> Either [Text] Plan
parsePlan text = case decode text of
    Failure errs -> Left $ map T.pack errs
    Success [] (PlanFile plan) -> checkPlan plan
    Success warnings _ -> Left $ map T.pack warnings


-- | The rules across mutants and keys.
checkPlan :: Plan -> Either [Text] Plan
checkPlan plan = case duplicates <> needTemplate of
    [] -> Right plan
    problems -> Left problems
  where
    ids = map (.mutantId) $ NE.toList plan.mutants
    duplicates =
        [ "two or more mutants have the id " <> renderMutantId i <> ": give each its own"
        | (i, n) <- Map.toList $ Map.fromListWith (+) [(i, 1 :: Int) | i <- ids]
        , n > 1
        ]
    needTemplate = case (plan.testOne, [m | m <- NE.toList plan.mutants, ExpectTestFails _ <- [m.expect]]) of
        (Nothing, m : _) ->
            [ "mutant "
                <> renderMutantId m.mutantId
                <> " expects a named test to fail, but the plan has no test-one: add test-one, an argv with {test} where the name goes"
            ]
        _ -> []


-- | The file's decoder; the plan's types stay free of TOML instances.
newtype PlanFile = PlanFile Plan


instance FromValue PlanFile where
    fromValue = parseTableFromValue $ do
        folder <- reqKey "folder"
        setup <- fromMaybe [] <$> optKeyOf "setup" (listOf $ \_ -> argv "setup")
        build <- optKeyOf "build" $ argv "build"
        test <- reqKeyOf "test" $ argv "test"
        testOne <- optKeyOf "test-one" testTemplate
        mutants <- reqKeyOf "mutant" $ \v -> do
            ms <- listOf (\_ -> parseTableFromValue mutantTable) v
            maybe (fail "mutant: give at least one [[mutant]]") pure $ NE.nonEmpty ms
        pure $ PlanFile Plan {folder, setup, build, test, testOne, mutants}


-- | The folder to mutate, for a plan read from this file: @folder@ from
-- the file's folder (an absolute @folder@ stands as it is).
planFolder :: FilePath -> Plan -> FilePath
planFolder planFile plan = takeDirectory planFile </> plan.folder


-- | A non-empty list of strings, the first not empty.
argv :: String -> Value' l -> Matcher l Argv
argv key v =
    listOf (const fromValue) v >>= \case
        program : args | not (T.null program) -> pure Argv {program, args}
        _ -> fail $ key <> ": give a program and its arguments, such as [\"cabal\", \"test\"]"


testTemplate :: Value' l -> Matcher l TestTemplate
testTemplate v = do
    a <- argv "test-one" v
    if any ("{test}" `T.isInfixOf`) (a.program : a.args)
        then pure $ TestTemplate a
        else fail "test-one: put {test} where the test's name goes, such as [\"cargo\", \"test\", \"{test}\"]"


mutantTable :: ParseTable l Mutant
mutantTable = do
    mutantId <- reqKeyOf "id" $ validated mkMutantId
    file <- reqKeyOf "file" $ validated mkSourcePath
    from <- reqKey "from"
    to <- reqKey "to"
    expect <- fromMaybe ExpectKilled <$> optKeyOf "expect" expectation
    case () of
        _
            | T.null from -> fail "from: must not be empty"
            | from == to -> fail "to: is the same as from, so the mutant changes nothing"
            | otherwise -> pure Mutant {mutantId, file, from, to, expect}


expectation :: Value' l -> Matcher l Expect
expectation = \case
    Text' _ "killed" -> pure ExpectKilled
    Text' _ other -> fail $ "expect: \"killed\" or { test = \"NAME\" }, not " <> show other
    table@(Table' _ _) ->
        parseTableFromValue
            ( reqKey "test" >>= \case
                "" -> fail "expect.test: give the test's name"
                name -> pure $ ExpectTestFails $ TestName name
            )
            table
    _ -> fail "expect: \"killed\" or { test = \"NAME\" }"


-- | A text value through a validating constructor.
validated :: (Text -> Either Text a) -> Value' l -> Matcher l a
validated mk v = do
    raw <- fromValue v
    either (fail . T.unpack) pure $ mk raw


-- | Why a mutant cannot be applied to its file.
data Refusal
    = -- | The file is not in the folder.
      FileMissing
    | -- | The file could not be read: why.
      Unreadable Text
    | -- | The file is not UTF-8 text.
      NotText
    | -- | @from@ occurs this many times (not once).
      FromCount Int
    deriving stock (Eq, Show)


-- | What went wrong, where, and what to do, for a person or an agent.
describeRefusal :: Mutant -> Refusal -> Text
describeRefusal m r =
    "mutant " <> renderMutantId m.mutantId <> ": " <> T.pack (sourcePath m.file) <> " " <> case r of
        FileMissing -> "is not in the folder: fix file, relative to the plan's folder"
        Unreadable why -> "could not be read (" <> why <> "): make it readable"
        NotText -> "is not UTF-8 text, so from cannot be matched: mutate a text file"
        FromCount 0 ->
            "does not hold the from text: copy it from the file exactly (spaces, line ends, quotes)"
        FromCount n ->
            "holds the from text "
                <> T.pack (show n)
                <> " times; it must occur exactly once: add the lines around it to from (and to)"


-- | Where the text occurs, overlaps counted (@aa@ is twice in @aaa@).
occurrences :: Text -> Text -> Int
occurrences needle = go 0
  where
    go !n t = case T.breakOn needle t of
        (_, rest)
            | T.null rest -> n
            | otherwise -> go (n + 1) (T.drop 1 rest)


-- | The file's new bytes, or why not: the file's bytes ('Nothing': no
-- such file).
applyMutant :: Mutant -> Maybe ByteString -> Either Refusal ByteString
applyMutant m = \case
    Nothing -> Left FileMissing
    Just bytes -> case TE.decodeUtf8' bytes of
        Left _ -> Left NotText
        Right text -> case occurrences m.from text of
            1 ->
                let (before, after) = T.breakOn m.from text
                 in Right $ TE.encodeUtf8 $ before <> m.to <> T.drop (T.length m.from) after
            n -> Left $ FromCount n
