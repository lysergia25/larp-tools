{- | Test builds: a build of a branch (play, or a branch on top of it)
packaged as a release would be, and kept where the host keeps test
builds ("LarpTools.TestStore": the fork owner's generic package
@larp-test@ on Forgejo, a pre-release of the fork on GitHub) instead of
released. The version is @<NAME>-<commit's first 12 hex digits>@. This
module holds their names, what their texts say first, a pre-release's
title and notes, their facts, and which versions a release makes stale.
All pure.
-}
module LarpTools.Publish.Tester
    ( -- * Names
      TesterName
    , parseTesterName
    , testerNameText
    , TestVersion (..)
    , testVersion
    , renderTestVersion
    , parseTestVersion
    , testPackage
    , testZipName

      -- * Texts and facts
    , TestBuild (..)
    , testHeader
    , TestRelease (..)
    , testReleaseTitle
    , testReleaseNotes
    , testerFacts

      -- * Pruning at release time
    , Ancestry (..)
    , PrunePlan (..)
    , planPrune
    ) where

import Data.Char (isDigit, isHexDigit, isLower)
import Data.List.NonEmpty (nonEmpty)
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Forge.Package (PackageName (..), PackageVersion (..))
import LarpTools.Forge.Types (BranchName (..), Sha, Tag (..), renderSha, shortSha)
import LarpTools.Publish.Facts (Change (..), Facts (..))
import LarpTools.Publish.PlayList (linuxName)
import LarpTools.Release.Spec (CacheLabel)


-- | What a test build is called (@--tester NAME@): lowercase letters,
-- digits and dashes, starting and ending with a letter or digit, at most
-- 32 characters.
newtype TesterName = TesterName Text
    deriving stock (Eq, Show)


-- | Read a name; 'Left' says what a name may be.
parseTesterName :: Text -> Either Text TesterName
parseTesterName raw
    | T.null raw || T.length raw > 32 = Left $ "a name of 1 to 32 characters, not '" <> raw <> "'"
    | not (T.all allowed raw) = Left $ "lowercase letters, digits and '-' only, not '" <> raw <> "'"
    | T.head raw == '-' || T.last raw == '-' = Left $ "a name that starts and ends with a letter or digit, not '" <> raw <> "'"
    | otherwise = Right $ TesterName raw
  where
    allowed c = (isLower c && c < '\128') || isDigit c || c == '-'


-- | The name as given.
testerNameText :: TesterName -> Text
testerNameText (TesterName t) = t


-- | A test build's version: its name and the first 12 hex digits of the
-- commit built.
data TestVersion = TestVersion
    { tester :: TesterName
    , commit12 :: Text
    }
    deriving stock (Eq, Show)


-- | The version of a build of a commit.
testVersion :: TesterName -> Sha -> TestVersion
testVersion tester commit = TestVersion {tester, commit12 = T.take 12 $ renderSha commit}


-- | @NAME-0123456789ab@, as the registry holds it.
renderTestVersion :: TestVersion -> PackageVersion
renderTestVersion v = PackageVersion $ testerNameText v.tester <> "-" <> v.commit12


-- | A registry version read back as a test build's; 'Nothing' for one
-- that is not @NAME-<12 lowercase hex digits>@.
parseTestVersion :: PackageVersion -> Maybe TestVersion
parseTestVersion (PackageVersion raw) = case T.breakOnEnd "-" raw of
    (front, hex)
        | Just name <- T.stripSuffix "-" front
        , T.length hex == 12
        , T.all (\c -> isHexDigit c && not (c >= 'A' && c <= 'F')) hex
        , Right tester <- parseTesterName name ->
            Just TestVersion {tester, commit12 = hex}
    _ -> Nothing


-- | The package every test build is a version of.
testPackage :: PackageName
testPackage = PackageName "larp-test"


-- | The zip's name: @larp-<release, saying Linux>-test-<version>-UPDATE.zip@.
testZipName :: Tag -> TestVersion -> Text
testZipName release v = "larp-" <> linuxName release <> "-test-" <> unPackageVersion (renderTestVersion v) <> "-UPDATE.zip"


-- | What the texts of a test build name: the branch built and its commit.
data TestBuild = TestBuild
    { branch :: BranchName
    , commit :: Sha
    }
    deriving stock (Eq, Show)


-- | The first line of a test build's @BUILD.txt@ and
-- @INSTALL-UPDATE.txt@.
testHeader :: TestBuild -> Text
testHeader t = "TEST BUILD (not a release): " <> t.branch.unBranchName <> " at " <> renderSha t.commit


-- | What a test build's pre-release says (GitHub).
data TestRelease = TestRelease
    { name :: TesterName
    , base :: Tag
    -- ^ The release the build updates.
    , build :: TestBuild
    , source :: Text
    -- ^ The branch on the fork, as a link.
    }
    deriving stock (Eq, Show)


-- | @Test build: NAME on the play stack, COMMIT@ (its first eight hex
-- digits).
testReleaseTitle :: TestRelease -> Text
testReleaseTitle r = "Test build: " <> testerNameText r.name <> " on the play stack, " <> shortSha r.build.commit


-- | The pre-release's notes, one line per paragraph: not a release, what
-- it is built on and from, how to install it, and its source.
testReleaseNotes :: TestRelease -> Text
testReleaseNotes r =
    T.unlines
        [ "**Test build, not a release.** An unofficial LarpCity build for Linux/Proton: "
            <> r.base.unTag
            <> " plus the changes in `Larp/BUILD.txt`, built from "
            <> r.build.branch.unBranchName
            <> " at "
            <> short
            <> ". It is not made or supported by the LarpCity team."
        , ""
        , "Install: LarpCity "
            <> r.base.unTag
            <> " must be installed first. Back up your `Larp` folder, then extract this zip into the folder that holds `Larp` (see `INSTALL-UPDATE.txt` inside)."
        , ""
        , "Source: " <> r.source <> " (" <> short <> ")."
        ]
  where
    short = shortSha r.build.commit


-- | A test build's facts from the facts of the play it is built on: its
-- branch and commit, its own shader cache label, and its commits past
-- play (their subjects, oldest first) as one extra change.
testerFacts :: TestBuild -> CacheLabel -> [Text] -> Facts -> Facts
testerFacts t cache subjects Facts {release, baseCommit, changes, switches} =
    Facts
        { release
        , baseCommit
        , commit = t.commit
        , snapshot = t.branch
        , cache
        , changes = changes <> [ExtraChange ne | Just ne <- [nonEmpty subjects]]
        , switches
        }


-- | Where a test build's commit stands against a release's play.
data Ancestry
    = -- | Not a test build's version.
      NotTestVersion
    | -- | The local repository has no single commit of its 12 digits.
      UnknownCommit
    | -- | Its commit is the release's play or one of its ancestors.
      InRelease
    | -- | Its commit is on another branch.
      NotInRelease
    deriving stock (Eq, Show, Bounded, Enum)


-- | What a release does with the test builds: delete those its play
-- holds; keep the rest, each with why.
data PrunePlan = PrunePlan
    { deletes :: [PackageVersion]
    , keeps :: [(PackageVersion, Text)]
    }
    deriving stock (Eq, Show)


-- | The plan for the versions there.
planPrune :: [(PackageVersion, Ancestry)] -> PrunePlan
planPrune found =
    PrunePlan
        { deletes = [v | (v, InRelease) <- found]
        , keeps = [(v, why a) | (v, a) <- found, a /= InRelease]
        }
  where
    why = \case
        NotTestVersion -> "not a test build's version"
        UnknownCommit -> "its commit is not in the local repository"
        NotInRelease -> "its commit is on another branch"
        InRelease -> "in the release"
