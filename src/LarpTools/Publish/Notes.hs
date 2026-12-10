{- | The release's texts, rendered from the typed facts alone: the body
(@notes.md@), the zip's @Larp/BUILD.txt@ (CRLF, like upstream's) and its
@INSTALL-UPDATE.txt@ (the install template filled in, as plain text).
Every function here is pure; the wording is release-notes.py's, byte for
byte, so a release's notes regenerate from its recorded facts.
-}
module LarpTools.Publish.Notes
    ( -- * Inputs
      Testing (..)
    , Rendering (..)
    , NotesError (..)
    , describeNotesError

      -- * Texts
    , notesBody
    , buildTxt
    , installMarkdown
    , installText

      -- * Pieces
    , changeInlines
    , switchInlines
    , cacheSentence
    , commitsText
    , linuxEnv
    , goingBack
    ) where

import Data.Char (isAsciiLower)
import Data.Foldable (toList)
import Data.List (intercalate)
import Data.Text (Text)
import Numeric.Natural (Natural)

import Data.Text qualified as T

import LarpTools.Forge.Types (BranchName (..), ForgeNumber (..), Sha, Tag (..), renderSha, shortSha)
import LarpTools.Publish.Facts (Adds (..), Change (..), Extra (..), Facts (..), Switch (..), SwitchKind (..))
import LarpTools.Publish.Markup
    ( Inline (..)
    , RepoSide (..)
    , Site
    , branchUrl
    , cleanImported
    , commitUrl
    , compareUrl
    , notifyProblems
    , pullUrl
    , releaseUrl
    , releasesUrl
    , renderMarkdown
    , renderPlain
    )
import LarpTools.Publish.PlainText (installPlainText)
import LarpTools.Publish.Tester (TestBuild, testHeader)
import LarpTools.Release.Sha256 (Sha256, renderSha256, renderSha256Upper)
import LarpTools.Release.Spec (CacheLabel (..), renderCacheLabel)


-- | Whether the snapshot was run locally before its release.
data Testing
    = Played
    | -- | Nobody ran it: every text says so first.
      Unplayed
    deriving stock (Eq, Show, Bounded, Enum)


-- | What the texts need besides the facts.
data Rendering = Rendering
    { site :: Site
    , facts :: Facts
    , testing :: Testing
    , template :: Text
    -- ^ The install template (@release/INSTALL.md@) as read.
    , zipName :: Text
    , exeSha :: Sha256
    -- ^ The zip's @Larp/bin/larp.exe@.
    , officialZip :: Text
    -- ^ The base release's UPDATE zip, for going back.
    , tester :: Maybe TestBuild
    -- ^ A test build ("LarpTools.Publish.Tester"): @BUILD.txt@ and
    -- @INSTALL-UPDATE.txt@ say so first.
    }
    deriving stock (Eq, Show)


-- | Why a text could not be made.
data NotesError
    = -- | The template has no heading the not-tested warning points to.
      NoGoingBack
    | -- | A placeholder the template has that nothing fills.
      UnknownPlaceholder Text
    | -- | The lead is empty or white space.
      BlankLead
    | -- | The body would notify upstream: each way.
      WouldNotify [Text]
    deriving stock (Eq, Show)


-- | One line for a person.
describeNotesError :: NotesError -> Text
describeNotesError = \case
    NoGoingBack -> "the install template has no \"" <> goingBack <> "\" heading for the not-tested warning to point to"
    UnknownPlaceholder p -> "unknown placeholder " <> p <> " in the install template"
    BlankLead -> "the lead is blank"
    WouldNotify problems -> "the notes would notify upstream: " <> T.intercalate "; " problems


-- | The release body: the title, the lead (what this release is for),
-- the not-tested warning for an unplayed snapshot, the summary, the
-- change list, the help-test settings (when any apply), the source, the
-- SHA-256 table (the zip's is given), then the install text. Refused
-- when it would notify upstream.
notesBody :: Rendering -> Maybe Text -> Sha256 -> Either NotesError Text
notesBody r lead zipSha = do
    leadLines <- case lead of
        Nothing -> Right []
        Just text
            | T.null (T.strip text) -> Left BlankLead
            | otherwise -> Right $ T.lines (T.strip text) <> [""]
    install <- installMarkdown r
    let f = r.facts
        baseLink = "[LarpCity " <> f.release.unTag <> "](" <> releaseUrl r.site f.release <> ")"
        parts =
            concat
                [ ["## LarpCity `" <> f.release.unTag <> "` + extra changes: Linux / Proton (unofficial)", ""]
                , leadLines
                , case r.testing of
                    Unplayed -> ["> [!WARNING]", "> " <> untested baseLink goingBack, ""]
                    Played -> []
                ,
                    [ "> - **Unofficial build.** It is not made or supported by the LarpCity team, so please do not report problems with it to them."
                        <> " Official LarpCity builds come only from "
                        <> releasesUrl r.site
                        <> "."
                    , "> - **Built on " <> baseLink <> ".** You need that release installed first."
                    , "> - **Shader cache:** " <> T.drop (T.length "Shader cache: ") (cacheSentence f.cache)
                    , "> - **Download:** `"
                        <> r.zipName
                        <> "`, an UPDATE zip: extract it into the folder that *contains* your `Larp` folder."
                    , ""
                    , "### What's in it"
                    , ""
                    , "- Built on " <> baseLink
                    ]
                , ["- " <> renderMarkdown (changeInlines r.site f.baseCommit c) | c <- f.changes]
                , [""]
                , if null f.switches
                    then []
                    else
                        [ "### Help test"
                        , ""
                        , "Each setting below goes on its own line in "
                            <> linuxEnv
                            <> " and takes effect the next time larp starts. Remove the line to go back."
                        , ""
                        ]
                            <> ["- " <> renderMarkdown (switchInlines r.site s) | s <- f.switches]
                            <> [""]
                ,
                    [ "### Source"
                    , ""
                    , "This build is commit `"
                        <> renderSha f.commit
                        <> "`, the tip of the branch ["
                        <> f.snapshot.unBranchName
                        <> "]("
                        <> branchUrl r.site f.snapshot.unBranchName
                        <> "). larp is GPL-3.0; that branch is its source."
                    , ""
                    , "It was built locally from that commit."
                    , ""
                    , "### SHA-256"
                    , ""
                    , "| File | SHA-256 |"
                    , "|---|---|"
                    , "| `" <> r.zipName <> "` | `" <> renderSha256Upper zipSha <> "` |"
                    , "| `Larp/bin/larp.exe` | `" <> renderSha256Upper r.exeSha <> "` |"
                    , ""
                    , T.dropWhileEnd (== '\n') install
                    ]
                ]
        body = T.intercalate "\n" parts <> "\n"
    case notifyProblems body of
        [] -> Right body
        problems -> Left $ WouldNotify problems


-- | The zip's @Larp/BUILD.txt@, every line ending in CRLF; a test
-- build's starts with its header.
buildTxt :: Rendering -> Text
buildTxt r =
    T.concat $
        map (<> "\r\n") $
            concat
                [ [testHeader t | Just t <- [r.tester]]
                ,
                    [ "LarpCity " <> f.release.unTag <> " + extra changes - Linux/Proton (UPDATE, unofficial)"
                    , "This is an unofficial build. It is not made or supported by the LarpCity team."
                        <> " Official LarpCity builds come only from "
                        <> releasesUrl r.site
                    ]
                , ["Tested locally before release: no" | r.testing == Unplayed]
                ,
                    [ "Branch: " <> f.snapshot.unBranchName
                    , "Source: " <> branchUrl r.site f.snapshot.unBranchName
                    , "Commit: " <> renderSha f.commit
                    , "Based on: LarpCity " <> f.release.unTag <> " (" <> renderSha f.baseCommit <> ")"
                    , "Includes: " <> T.intercalate ", " [renderPlain (changeInlines r.site f.baseCommit c) | c <- f.changes]
                    , "Shader Cache Impact: " <> renderCacheLabel f.cache <> " vs " <> f.release.unTag
                    , "larp.exe SHA-256: " <> renderSha256Upper r.exeSha
                    ]
                ]
  where
    f = r.facts


-- | The install template with every placeholder filled in.
installMarkdown :: Rendering -> Either NotesError Text
installMarkdown r
    | not (goingBack `T.isInfixOf` r.template) = Left NoGoingBack
    | otherwise = case leftover filled of
        Just p -> Left $ UnknownPlaceholder p
        Nothing -> Right filled
  where
    f = r.facts
    filled =
        foldl
            (\text (key, value) -> T.replace key value text)
            r.template
            [ ("{exe_sha}", renderSha256 r.exeSha)
            , ("{release}", f.release.unTag)
            , ("{release_url}", releaseUrl r.site f.release)
            , ("{zip}", r.zipName)
            , ("{official_zip}", r.officialZip)
            , ("{cache_impact}", cacheSentence f.cache)
            ]
    -- The first {name} left: braces around lowercase letters and _.
    leftover text = case T.breakOn "{" text of
        (_, "") -> Nothing
        (_, rest) ->
            let (name, after) = T.span (\c -> isAsciiLower c || c == '_') (T.drop 1 rest)
             in if not (T.null name) && "}" `T.isPrefixOf` after
                    then Just $ "{" <> name <> "}"
                    else leftover (T.drop 1 rest)


-- | The zip's @INSTALL-UPDATE.txt@: the install text as plain text,
-- after the not-tested warning for an unplayed snapshot; a test build's
-- starts with its header.
installText :: Rendering -> Either NotesError Text
installText r = do
    md <- installMarkdown r
    let link = "[LarpCity " <> r.facts.release.unTag <> "](" <> releaseUrl r.site r.facts.release <> ")"
        withWarning = case r.testing of
            Played -> md
            Unplayed -> T.replace "**" "" (untested link (T.toUpper goingBack)) <> "\n\n" <> md
    pure $ maybe "" (\t -> testHeader t <> "\n\n") r.tester <> installPlainText withWarning


-- | The not-tested warning: the base release as a link, and the "Going
-- back" heading as the text that follows prints it.
untested :: Text -> Text -> Text
untested link heading =
    "**Not tested locally yet.** This build passed its automated tests and builds,"
        <> " but has not been run locally yet. If you want a build known to work, use the"
        <> " official "
        <> link
        <> " instead. If something goes wrong, go back as described under \""
        <> heading
        <> "\" below."


-- | The install template's heading the warning points to.
goingBack :: Text
goingBack = "Going back"


-- | Where larp's Linux settings go, as the texts write it.
linuxEnv :: Text
linuxEnv = "`~/.config/larp/linux.env`"


-- | The install text's sentence about the shader cache.
cacheSentence :: CacheLabel -> Text
cacheSentence = \case
    Full -> "Shader cache: the first start after updating rebuilds the shader cache. It is slow, but only once."
    PartialOrFull ->
        "Shader cache: the first start after updating may rebuild some or all of the shader cache."
            <> " It can be slow, but only once."
    ProbablyNone -> "Shader cache: the shader cache should be reused, so the first start should take the usual time."


-- | One change, as the list shows it; the base commit starts each
-- compare link.
changeInlines :: Site -> Sha -> Change -> [Inline]
changeInlines site base = \case
    UpstreamAt {name, at, date, count} ->
        [ Anchor ("LarpCity " <> name <> " at " <> shortSha at) (commitUrl site at)
        , Str $ " (" <> T.pack (show date) <> ")"
        ]
            <> adds Adds {count, side = UpstreamSide, tip = at}
    PullChange {number, title, extra, adds = added} ->
        [pullAnchor site number, Str " "]
            <> cleanImported site title
            <> maybe [] extraInlines extra
            <> maybe [] adds added
    ExtraChange subjects ->
        let cleaned = map (cleanImported site) $ toList subjects
            counted = [Str $ commitsText (fromIntegral $ length cleaned) <> ": " | length cleaned > 1]
         in Str "extra change: " : counted <> intercalate [Str "; "] cleaned
  where
    extraInlines = \case
        Plus subject -> Str ", plus: " : cleanImported site subject
        Hardening n from to ->
            [Str ", with hardening from this fork (", Link (commitsText n) (compareUrl site ForkSide from to), Str ")"]
    adds a = [Str ", adding ", Link (commitsText a.count) (compareUrl site a.side base a.tip), Str " to the base release"]


-- | One help-test setting.
switchInlines :: Site -> Switch -> [Inline]
switchInlines site s = case s.kind of
    Undo area ->
        [Str "If "]
            <> cleanImported site area
            <> [Str $ " looks wrong, try " <> setting <> " in " <> linuxEnv <> ": if that fixes it, the cause is ", pullAnchor site s.number, Str "."]
    Try what watch ->
        [Str $ "**Experiment (off by default):** " <> setting <> " in " <> linuxEnv <> " "]
            <> cleanImported site what
            <> [Str ". Watch for "]
            <> cleanImported site watch
            <> [Str ". It comes with ", pullAnchor site s.number, Str "."]
  where
    setting = "`" <> s.variable <> "=" <> s.value <> "`"


pullAnchor :: Site -> ForgeNumber -> Inline
pullAnchor site n = Anchor ("#" <> T.pack (show n.unForgeNumber)) (pullUrl site n)


-- | @1 commit@, @N commits@.
commitsText :: Natural -> Text
commitsText n = T.pack (show n) <> if n == 1 then " commit" else " commits"
