{- | A small parser over 'Text' for the fixed wording of larp's log lines:
literal words, numbers as printed (@12.5@, @1534979@, @0x887A0005@) and
the text up to a separator. Each parser takes what it reads from the
front and fails without a message: a line that does not read is not the
line looked for.
-}
module LarpTools.PlayLog.Parse
    ( P
    , runP
    , parseAll
    , lit
    , decimal
    , natural
    , till
    , rest
    , end
    , optionalP
    , takeWhileP
    , quotedString
    ) where

import Control.Applicative (Alternative (..), optional)
import Data.Bifunctor (first)
import Data.Char (isDigit)
import Data.Scientific (Scientific, scientific)
import Data.Text (Text)
import Numeric.Natural (Natural)

import Data.Text qualified as T


-- | A parser: what it read and the text after it, or nothing.
newtype P a = P (Text -> Maybe (a, Text))


instance Functor P where
    fmap f (P p) = P $ fmap (first f) . p


instance Applicative P where
    pure a = P $ \t -> Just (a, t)
    P pf <*> P pa = P $ \t -> do
        (f, t') <- pf t
        (a, t'') <- pa t'
        pure (f a, t'')


instance Monad P where
    P p >>= k = P $ \t -> do
        (a, t') <- p t
        let P q = k a
        q t'


instance MonadFail P where
    fail _ = empty


instance Alternative P where
    empty = P $ const Nothing
    P p <|> P q = P $ \t -> p t <|> q t


-- | Run a parser on the front of a text.
runP :: P a -> Text -> Maybe (a, Text)
runP (P p) = p


-- | Run a parser that must read the whole text.
parseAll :: P a -> Text -> Maybe a
parseAll p t = fst <$> runP (p <* end) t


-- | Exactly these characters.
lit :: Text -> P ()
lit word = P $ fmap ((),) . T.stripPrefix word


-- | A number as larp prints one with @{:.N}@: digits, then a point and
-- more digits, read exactly.
decimal :: P Scientific
decimal = P $ \t ->
    let (whole, after) = T.span isDigit t
        (fraction, after') = case T.uncons after of
            Just ('.', more) | Just (d, _) <- T.uncons more, isDigit d -> T.span isDigit more
            _ -> ("", after)
        digits = whole <> fraction
     in if T.null whole
            then Nothing
            else Just (scientific (read $ T.unpack digits) (negate $ T.length fraction), after')


-- | Digits, as a natural number.
natural :: P Natural
natural = P $ \t ->
    let (digits, after) = T.span isDigit t
     in if T.null digits then Nothing else Just (read $ T.unpack digits, after)


-- | The text up to the first occurrence of the separator, which is read
-- too and not returned.
till :: Text -> P Text
till separator = P $ \t ->
    let (before, after) = T.breakOn separator t
     in if T.null after then Nothing else Just (before, T.drop (T.length separator) after)


-- | Everything left.
rest :: P Text
rest = P $ \t -> Just (t, "")


-- | Nothing left.
end :: P ()
end = P $ \t -> if T.null t then Just ((), t) else Nothing


-- | The parser's value, or 'Nothing' (reading nothing) where it fails.
optionalP :: P a -> P (Maybe a)
optionalP = optional


-- | The characters from the front that pass the test (perhaps none).
takeWhileP :: (Char -> Bool) -> P Text
takeWhileP test = P $ Just . T.span test


-- | A string as Rust's debug format writes one: in double quotes, with
-- @\\"@ and @\\\\@ (and any other escaped character) read as the
-- character.
quotedString :: P Text
quotedString = lit "\"" *> go []
  where
    go acc = P $ \t ->
        let (chunk, after) = T.break (\c -> c == '"' || c == '\\') t
         in case T.uncons after of
                Just ('"', more) -> Just (T.concat $ reverse $ chunk : acc, more)
                Just ('\\', more) | Just (c, more') <- T.uncons more -> runP (go (T.singleton c : chunk : acc)) more'
                _ -> Nothing
