{- | The privacy scan text passes before it is posted (a review's body and
inline comments, a comment, a pull request's title and body, a
dismissal's message): no line may contain a configured term. Terms match
case-insensitively anywhere in a line; a term ending in @\\b@ matches
only where no letter, digit or underscore follows, as grep's word
boundary did in the old script. The terms are configuration
(@[review] privacy-terms@), never source: they name what must not leak.
-}
module LarpTools.Review.Privacy
    ( Term
    , mkTerm
    , renderTerm
    , withoutTerm
    , Source (..)
    , PrivacyHit (..)
    , scan
    , scanTitle
    , describeHit
    ) where

import Data.Char (isAlphaNum)
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Review.Comments (DraftComment (..))


-- | A term to keep out of posted text.
data Term = Term
    { spelling :: Text
    -- ^ As configured.
    , core :: Text
    -- ^ Case-folded, without a trailing @\\b@.
    , wordEnd :: Bool
    }
    deriving stock (Eq, Show)


-- | Accept a non-empty term; @\\b@ may only end it.
mkTerm :: Text -> Either Text Term
mkTerm spelling
    | T.null base = Left "a privacy term must not be empty"
    | "\\b" `T.isInfixOf` base = Left $ "a privacy term may only end in \\b: " <> spelling
    | otherwise = Right Term {spelling, core = T.toCaseFold base, wordEnd}
  where
    (base, wordEnd) = maybe (spelling, False) (,True) $ T.stripSuffix "\\b" spelling


-- | The term as configured.
renderTerm :: Term -> Text
renderTerm term = term.spelling


-- | The terms without one, named as configured (to let a review through
-- that must name it); 'Left' if no term is spelled so.
withoutTerm :: Text -> [Term] -> Either Text [Term]
withoutTerm spelling terms
    | any ((== spelling) . (.spelling)) terms = Right $ filter ((/= spelling) . (.spelling)) terms
    | otherwise = Left $ "--allow names no configured privacy term: " <> spelling


-- | Where a hit is: a line of the body, a line of a comment's body (both
-- counted from 1), or a title.
data Source
    = BodyLine Int
    | CommentLine Int Int
    | TitleText
    deriving stock (Eq, Show)


-- | A line holding a term.
data PrivacyHit = PrivacyHit
    { source :: Source
    , line :: Text
    , term :: Term
    }
    deriving stock (Eq, Show)


-- | Every line of the body and the comments that holds a term, with the
-- first term it holds.
scan :: [Term] -> Text -> [DraftComment] -> [PrivacyHit]
scan terms body comments =
    hits BodyLine body <> concat [hits (CommentLine c.index) c.body | c <- comments]
  where
    hits source text =
        [ PrivacyHit (source n) line term
        | (n, line) <- zip [1 ..] $ T.lines text
        , term : _ <- [filter (`within` line) terms]
        ]


-- | A title that holds a term, with the first term it holds.
scanTitle :: [Term] -> Text -> [PrivacyHit]
scanTitle terms title = [PrivacyHit TitleText title term | term : _ <- [filter (`within` title) terms]]


-- | Whether the term occurs in the line.
within :: Term -> Text -> Bool
within term line = any ends $ drop 1 $ T.splitOn term.core folded
  where
    folded = T.toCaseFold line
    ends after = not term.wordEnd || maybe True (not . wordChar . fst) (T.uncons after)
    wordChar c = isAlphaNum c || c == '_'


-- | @body line N: TEXT@, @comment N line M: TEXT@ or @title: TEXT@.
describeHit :: PrivacyHit -> Text
describeHit hit = place <> ": " <> hit.line
  where
    place = case hit.source of
        BodyLine n -> "body line " <> tshow n
        CommentLine c n -> "comment " <> tshow c <> " line " <> tshow n
        TitleText -> "title"
    tshow :: Int -> Text
    tshow = T.pack . show
