{- | The checks a release's public texts pass, besides 'notifyProblems'
(the body notifies no one upstream):

- our own words (the lead, the install template, the switches' texts,
  our commits' subjects in the list) never say "game", never speak in
  the first person (we, our, us, I), and name none of our logins;
- no text holds a machine path (@/home/@) or a configured term
  (@[publish] public-text-terms@, matched as privacy terms are), outside
  the host's own URLs.

Upstream's pull request titles are upstream's words: they pass the
notify check and the terms, not the word rules.
-}
module LarpTools.Publish.PublicText
    ( ownWordProblems
    , termProblems
    , firstPersonWords
    ) where

import Data.Char (isAlphaNum, isSpace)
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Review.Privacy (PrivacyHit (..), Source (..), Term, renderTerm, scan)


-- | Problems in a text of our own words (named for the message), given
-- our logins: "game", first-person words, a login.
ownWordProblems :: [Text] -> Text -> Text -> [Text]
ownWordProblems logins what text =
    concat
        [ [what <> " says \"game\"" | "game" `elem` map T.toLower (wordsOf bare)]
        , [what <> " speaks in the first person (" <> T.intercalate ", " found <> ")" | let found = firstPersonWords text, not (null found)]
        , [what <> " names " <> login | login <- logins, not (T.null login), T.toLower login `T.isInfixOf` T.toLower bare]
        ]
  where
    bare = withoutUrls text


-- | Problems in any public text: a machine path or a configured term,
-- outside the host's own URLs (its web root given).
termProblems :: Text -> [Term] -> Text -> Text -> [Text]
termProblems web terms what text =
    [what <> " holds a machine path (/home/)" | any ("/home/" `T.isInfixOf`) lines']
        <> [what <> " line " <> T.pack (show n) <> " holds \"" <> renderTerm hit.term <> "\"" | hit <- scan terms (T.unlines lines') [], BodyLine n <- [hit.source]]
  where
    lines' = map withoutHostUrls $ T.lines text
    withoutHostUrls line = case T.splitOn (web <> "/") line of
        first : rest -> T.concat $ first : map (T.dropWhile (\c -> not (isSpace c) && c /= ')')) rest
        [] -> line


-- | The first-person words in a text, in order: we, our and us in any
-- case, I as written. Code spans, link targets and URLs are skipped; "us"
-- right after a number is a unit (12 us), and "I/O" is not "I".
firstPersonWords :: Text -> [Text]
firstPersonWords = go Nothing Nothing . T.unpack . withoutUrls . withoutLinkTargets . withoutCode
  where
    -- The two characters before, nearest last.
    go _ _ [] = []
    go before2 before1 s@(c : rest)
        | wordChar c =
            let (word, after) = span wordChar s
                w = T.pack word
                unit = before1 == Just ' ' && maybe False (`elem` ['0' .. '9']) before2
                isI = w == "I" && not (slashWord after)
                hit = not unit && (T.toLower w `elem` ["we", "our", "us"] || isI)
                (b2, b1) = lastTwo before1 word
             in [w | hit] <> go b2 b1 after
        | otherwise = go before1 (Just c) rest
    lastTwo before1 word = case reverse word of
        a : b : _ -> (Just b, Just a)
        [a] -> (before1, Just a)
        [] -> (Nothing, before1)
    slashWord = \case
        d : w : _ -> d `elem` ("/.-" :: String) && wordChar w
        _ -> False


-- | @`...`@ on one line, each made a space.
withoutCode :: Text -> Text
withoutCode = T.pack . go . T.unpack
  where
    go = \case
        '`' : rest
            | (_, '`' : after) <- break (`elem` ("`\n" :: String)) rest -> ' ' : go after
            | otherwise -> '`' : go rest
        c : rest -> c : go rest
        [] -> []


-- | @](target)@ made @]@.
withoutLinkTargets :: Text -> Text
withoutLinkTargets = T.pack . go . T.unpack
  where
    go = \case
        ']' : '(' : rest
            | (_, ')' : after) <- break (\c -> c == ')' || isSpace c) rest -> ']' : go after
        c : rest -> c : go rest
        [] -> []


-- | Every @http://@ or @https://@ and the non-space run after it made a
-- space.
withoutUrls :: Text -> Text
withoutUrls = T.pack . go . T.unpack
  where
    go s = case s of
        'h' : 't' : 't' : 'p' : more
            | Just after <- scheme more
            , (url, rest) <- break isSpace after
            , not (null url) ->
                ' ' : go rest
        c : rest -> c : go rest
        [] -> []
    scheme = \case
        ':' : '/' : '/' : after -> Just after
        's' : ':' : '/' : '/' : after -> Just after
        _ -> Nothing


-- | Python's words: runs of letters, digits and underscores.
wordsOf :: Text -> [Text]
wordsOf = filter (not . T.null) . T.split (not . wordChar)


wordChar :: Char -> Bool
wordChar c = isAlphaNum c || c == '_'
