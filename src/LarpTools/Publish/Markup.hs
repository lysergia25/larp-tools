{- | The release texts' inline pieces, and where they link. A piece of
text renders as markdown for the release body and as plain text for the
zip's @BUILD.txt@; 'cleanImported' turns text from the forge or git
(titles, commit subjects) into pieces that notify no one: no @\@@, and
every @#N@ or @owner/repo#N@ a link ('notifyProblems' checks a body).

The patterns are release-notes.py's, matched by hand: @owner/repo#N@ is
@\\b([\\w.-]+/[\\w.-]+)#(\\d+)\\b@, a bare @#N@ is
@(?<![\\w/])#(\\d+)\\b@, and a markdown link is
@\\[[^\\]]*\\]\\([^)\\s]*\\)@ (a word character is a letter, a digit or
@_@).
-}
module LarpTools.Publish.Markup
    ( -- * Pieces
      Inline (..)
    , renderMarkdown
    , renderPlain
    , markdownToPlain

      -- * Where things are
    , Site (..)
    , RepoSide (..)
    , upstreamUrl
    , forkUrl
    , pullUrl
    , issueUrl
    , commitUrl
    , compareUrl
    , branchUrl
    , releaseUrl
    , releasesUrl
    , githubIssueUrl

      -- * Imported text
    , cleanImported
    , notifyProblems

      -- * The matchers, for tests
    , Segment (..)
    , repoRefs
    , bareRefs
    , linkSpans
    ) where

import Data.Char (isAlphaNum, isDigit, isSpace)
import Data.Text (Text)
import Numeric.Natural (Natural)

import Data.Text qualified as T

import LarpTools.Forge.Kind (ForgeKind (..))
import LarpTools.Forge.Types (ForgeNumber (..), RepoRef, Sha, Tag (..), renderRepoRef, renderSha)
import LarpTools.Publish.Numbers (ImportedNumber (..), NumberShift, toForge)


-- | A piece of a release text.
data Inline
    = -- | Text as it is; plain text drops its backticks, as the script did.
      Str Text
    | -- | A link whose address plain text keeps: @label (url)@.
      Link Text Text
    | -- | A link plain text shows by its label alone.
      Anchor Text Text
    deriving stock (Eq, Show)


-- | Markdown: links as @[label](url)@.
renderMarkdown :: [Inline] -> Text
renderMarkdown = T.concat . map piece
  where
    piece = \case
        Str t -> t
        Link label url -> "[" <> label <> "](" <> url <> ")"
        Anchor label url -> "[" <> label <> "](" <> url <> ")"


-- | Plain text: a link as @label (url)@ (just the label when the two
-- are the same), an anchor as its label, no backticks.
renderPlain :: [Inline] -> Text
renderPlain = T.concat . map piece
  where
    piece = \case
        Str t -> T.filter (/= '`') t
        Link label url
            | label == url -> label
            | otherwise -> label <> " (" <> url <> ")"
        Anchor label _ -> label


-- | Any markdown line as plain text, as release-notes.py's @plain@: each
-- link as @label (url)@ (or the label when the two are the same), then
-- every backtick dropped.
markdownToPlain :: Text -> Text
markdownToPlain text = T.filter (/= '`') $ T.concat $ map piece $ linkSpans text
  where
    piece = \case
        Plain t -> t
        Found (label, url)
            | label == url -> label
            | otherwise -> label <> " (" <> url <> ")"


-- | The host's forge and web root, the two repositories a release
-- names, and how the host numbers imported pull requests and issues.
-- Every link a text holds is made from it.
data Site = Site
    { forge :: ForgeKind
    -- ^ Pages are where the forge puts them (a pull request is
    -- @/pulls/N@ on Forgejo, @/pull/N@ on GitHub).
    , web :: Text
    -- ^ The forge's web root, without a trailing slash.
    , upstream :: RepoRef
    , fork :: RepoRef
    , shift :: NumberShift
    }
    deriving stock (Eq, Show)


-- | Which repository a compare link is on: upstream holds upstream's
-- branches and pull requests; the fork holds every commit a snapshot
-- merged.
data RepoSide
    = UpstreamSide
    | ForkSide
    deriving stock (Eq, Show, Bounded, Enum)


upstreamUrl, forkUrl :: Site -> Text
upstreamUrl site = site.web <> "/" <> renderRepoRef site.upstream
forkUrl site = site.web <> "/" <> renderRepoRef site.fork


-- | An upstream pull request's page.
pullUrl :: Site -> ForgeNumber -> Text
pullUrl site n = upstreamUrl site <> segment <> number n
  where
    segment = case site.forge of
        Forgejo -> "/pulls/"
        GitHub -> "/pull/"


-- | An upstream issue's page (a pull request's number works too).
issueUrl :: Site -> ForgeNumber -> Text
issueUrl site n = upstreamUrl site <> "/issues/" <> number n


-- | An upstream commit's page.
commitUrl :: Site -> Sha -> Text
commitUrl site sha = upstreamUrl site <> "/commit/" <> renderSha sha


-- | The commits from one commit to another, on one side.
compareUrl :: Site -> RepoSide -> Sha -> Sha -> Text
compareUrl site side from to = repoUrl <> "/compare/" <> renderSha from <> "..." <> renderSha to
  where
    repoUrl = case side of
        UpstreamSide -> upstreamUrl site
        ForkSide -> forkUrl site


-- | A branch of the fork: @/src/branch/B@ on Forgejo, @/tree/B@ on
-- GitHub.
branchUrl :: Site -> Text -> Text
branchUrl site branch = forkUrl site <> segment <> branch
  where
    segment = case site.forge of
        Forgejo -> "/src/branch/"
        GitHub -> "/tree/"


-- | Upstream's release of a tag.
releaseUrl :: Site -> Tag -> Text
releaseUrl site tag = releasesUrl site <> "/tag/" <> tag.unTag


-- | Upstream's releases.
releasesUrl :: Site -> Text
releasesUrl site = upstreamUrl site <> "/releases"


-- | Another repository's issue: those live on GitHub.
githubIssueUrl :: Text -> Natural -> Text
githubIssueUrl repo n = "https://github.com/" <> repo <> "/issues/" <> T.pack (show n)


number :: ForgeNumber -> Text
number n = T.pack $ show n.unForgeNumber


-- | Text from the forge or git, made safe for a release body: every @\@@
-- dropped, brackets made parentheses, @owner/repo#N@ a link (upstream's
-- issue for the upstream repository, else GitHub's), and every other
-- @#N@ a link to upstream's issue N. N is an imported number: the link
-- names it as the host numbers it.
cleanImported :: Site -> Text -> [Inline]
cleanImported site raw = concatMap bare $ repoRefs simple
  where
    simple = T.map paren $ T.filter (/= '@') raw
    paren = \case
        '[' -> '('
        ']' -> ')'
        c -> c
    bare = \case
        Plain t -> [either Str issueLink piece | piece <- segmentsOf $ bareRefs t]
        Found (repo, n)
            | repo == renderRepoRef site.upstream -> [issueLink n]
            | otherwise -> [Link (repo <> " issue " <> T.pack (show n)) (githubIssueUrl repo n)]
    issueLink n =
        let forge = toForge site.shift (ImportedNumber n)
         in Link ("#" <> number forge) (issueUrl site forge)
    segmentsOf = map $ \case
        Plain t -> Left t
        Found n -> Right n


-- | Ways a release body could notify upstream's people or pull requests:
-- an @\@@, an @owner/repo#N@, or a @#N@ outside a link's label. Empty
-- when the body is clean.
notifyProblems :: Text -> [Text]
notifyProblems body =
    concat
        [ ["contains @" | "@" `T.isInfixOf` body]
        , take 1 ["owner/repo#N reference: " <> repo <> "#" <> T.pack (show n) | Found (repo, n) <- repoRefs body]
        , take 1 ["#N outside a link label: #" <> T.pack (show n) | Found n <- bareRefs outsideLinks]
        ]
  where
    outsideLinks = T.concat [t | Plain t <- linkSpans body]


-- | Text cut at a pattern's matches.
data Segment a
    = Plain Text
    | Found a
    deriving stock (Eq, Show)


-- | Every @owner/repo#N@ (leftmost first, not overlapping): the
-- repository and the number.
repoRefs :: Text -> [Segment (Text, Natural)]
repoRefs = scan AfterMatchText go
  where
    go prev s
        | boundary prev (headMay s)
        , (one, '/' : rest) <- span repoChar s
        , not (null one)
        , (two, '#' : rest') <- span repoChar rest
        , not (null two)
        , (digits, after) <- span isDigit rest'
        , not (null digits)
        , not (maybe False wordChar (headMay after)) =
            Just ((T.pack (one <> "/" <> two), read digits), after)
        | otherwise = Nothing
    repoChar c = wordChar c || c == '.' || c == '-'


-- | Every @#N@ not after a word character or @/@: the number. Right
-- after a match, the text is taken to start afresh: cleaning puts a link
-- there, and the check reads a body cut at its links, so a @#N@ right
-- after another counts.
bareRefs :: Text -> [Segment Natural]
bareRefs = scan AfterMatchEdge go
  where
    go prev s
        | '#' : rest <- s
        , not (maybe False (\c -> wordChar c || c == '/') prev)
        , (digits, after) <- span isDigit rest
        , not (null digits)
        , not (maybe False wordChar (headMay after)) =
            Just (read digits, after)
        | otherwise = Nothing


-- | Every markdown link: its label and address.
linkSpans :: Text -> [Segment (Text, Text)]
linkSpans = scan AfterMatchText go
  where
    go _ s
        | '[' : rest <- s
        , (label, ']' : '(' : rest') <- break (== ']') rest
        , (url, ')' : after) <- break (\c -> c == ')' || isSpace c) rest' =
            Just ((T.pack label, T.pack url), after)
        | otherwise = Nothing


-- | Cut a text at the matches a matcher finds, trying each position from
-- the left (given the character before it) as a regular expression
-- search does.
scan :: AfterMatch -> (Maybe Char -> String -> Maybe (a, String)) -> Text -> [Segment a]
scan afterMatch match = go Nothing [] . T.unpack
  where
    -- held: the plain characters since the last match, newest first.
    go _ held [] = flush held []
    go prev held s@(c : rest) = case match prev s of
        Just (found, after) -> flush held $ Found found : go (prevAfter s after) [] after
        Nothing -> go (Just c) (c : held) rest
    flush held more
        | null held = more
        | otherwise = Plain (T.pack $ reverse held) : more
    prevAfter s after = case afterMatch of
        AfterMatchEdge -> Nothing
        AfterMatchText -> case reverse $ take (length s - length after) s of
            c : _ -> Just c
            [] -> Nothing


-- | What the character before the text after a match is taken to be.
data AfterMatch
    = -- | The match's last character, as a regular expression search sees it.
      AfterMatchText
    | -- | None: the text starts afresh there.
      AfterMatchEdge


-- | Python's @\\b@ between two characters (none: the text's edge).
boundary :: Maybe Char -> Maybe Char -> Bool
boundary a b = maybe False wordChar a /= maybe False wordChar b


-- | Python's @\\w@: a letter, a digit or an underscore.
wordChar :: Char -> Bool
wordChar c = isAlphaNum c || c == '_'


headMay :: [a] -> Maybe a
headMay = \case
    x : _ -> Just x
    [] -> Nothing
