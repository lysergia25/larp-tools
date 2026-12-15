{- | Text with parts marked for emphasis: a failure, a warning, a pass,
the one thing to look at. Reports are rendered as 'Styled'; the printer
decides whether a mark becomes colour ("LarpTools.Colour"). The words
are the same either way: 'plainText' is the report as a log, a pipe or
a test reads it.
-}
module LarpTools.Styled
    ( Styled
    , Emphasis (..)
    , plain
    , emphasise
    , warnLine
    , plainText
    , pieces
    , styledLines
    , styledLength
    , takeStyled
    , dropStyled
    , stripStartStyled
    , stripEndStyled
    , mapStyled
    , justifyLeftStyled
    ) where

import Data.Char (isSpace)
import Data.String (IsString (..))
import Data.Text (Text)

import Data.Text qualified as T


-- | What a mark says; the palette ("LarpTools.Colour") picks its colour.
data Emphasis
    = -- | A failure: @FAIL@, a surviving mutant.
      Failure
    | -- | A warning: @WARN@, a skipped check.
      Warning
    | -- | A pass: @OK@, a killed mutant.
      Success
    | -- | The one thing to look at: a verdict, a moved head, a conflict.
      Focus
    deriving stock (Eq, Show, Bounded, Enum)


-- | Text, each piece marked or not. Neighbouring pieces with the same
-- mark are one piece, and no piece is empty, so equal text with equal
-- marks is equal.
newtype Styled = Styled [Piece]
    deriving stock (Eq, Show)


data Piece = Piece
    { mark :: Maybe Emphasis
    , text :: Text
    }
    deriving stock (Eq, Show)


instance Semigroup Styled where
    Styled a <> Styled b = Styled $ joinPieces a b


instance Monoid Styled where
    mempty = Styled []


-- | A literal is plain text.
instance IsString Styled where
    fromString = plain . T.pack


-- | Text with no mark.
plain :: Text -> Styled
plain = piece Nothing


-- | Text with a mark.
emphasise :: Emphasis -> Text -> Styled
emphasise = piece . Just


-- | A warning as a line: @STEP: WARN: MESSAGE@, or @WARN: MESSAGE@ when
-- the step is empty, the @WARN@ marked.
warnLine :: Text -> Text -> Styled
warnLine step message =
    plain (if T.null step then "" else step <> ": ") <> emphasise Warning "WARN" <> plain (": " <> message)


piece :: Maybe Emphasis -> Text -> Styled
piece mark text
    | T.null text = mempty
    | otherwise = Styled [Piece {mark, text}]


joinPieces :: [Piece] -> [Piece] -> [Piece]
joinPieces a b = case (reverse a, b) of
    (lastA : restA, firstB : restB)
        | lastA.mark == firstB.mark -> reverse restA <> (lastA {text = lastA.text <> firstB.text} : restB)
    _ -> a <> b


-- | The words without their marks.
plainText :: Styled -> Text
plainText (Styled ps) = T.concat $ map (.text) ps


-- | The pieces in order, each with its mark.
pieces :: Styled -> [(Maybe Emphasis, Text)]
pieces (Styled ps) = [(p.mark, p.text) | p <- ps]


-- | Each line followed by a newline, as 'T.unlines'.
styledLines :: [Styled] -> Styled
styledLines = foldMap (<> plain "\n")


-- | The length of the words.
styledLength :: Styled -> Int
styledLength = T.length . plainText


-- | The first n characters, marks kept.
takeStyled :: Int -> Styled -> Styled
takeStyled n = fst . splitStyled n


-- | All but the first n characters, marks kept.
dropStyled :: Int -> Styled -> Styled
dropStyled n = snd . splitStyled n


splitStyled :: Int -> Styled -> (Styled, Styled)
splitStyled n (Styled ps) = go n ps
  where
    go _ [] = (mempty, mempty)
    go k (p : rest)
        | k <= 0 = (mempty, Styled (p : rest))
        | T.length p.text <= k = let (a, b) = go (k - T.length p.text) rest in (piece p.mark p.text <> a, b)
        | otherwise = let (a, b) = T.splitAt k p.text in (piece p.mark a, piece p.mark b <> Styled rest)


-- | Without leading white space, as 'T.stripStart'.
stripStartStyled :: Styled -> Styled
stripStartStyled (Styled ps) = case ps of
    [] -> mempty
    p : rest -> case T.stripStart p.text of
        "" -> stripStartStyled (Styled rest)
        kept -> piece p.mark kept <> Styled rest


-- | Without trailing white space, as 'T.stripEnd'.
stripEndStyled :: Styled -> Styled
stripEndStyled (Styled ps) = case reverse ps of
    [] -> mempty
    p : rest -> case T.dropWhileEnd isSpace p.text of
        "" -> stripEndStyled (Styled $ reverse rest)
        kept -> Styled (reverse rest) <> piece p.mark kept


-- | Each character mapped, marks kept.
mapStyled :: (Char -> Char) -> Styled -> Styled
mapStyled f (Styled ps) = Styled [p {text = T.map f p.text} | p <- ps]


-- | Padded with plain spaces to at least n characters, as 'T.justifyLeft'.
justifyLeftStyled :: Int -> Styled -> Styled
justifyLeftStyled n s = s <> plain (T.replicate (n - styledLength s) " ")
