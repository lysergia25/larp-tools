{- | Upstream's @Larp/BUILD.txt@, as the spec describes it: free header
lines (a title, a note), then @Name: value@ fields in a fixed order, each
line ending in CRLF as upstream's text files do. Parsing and rendering
round-trip.
-}
module LarpTools.Release.BuildTxt
    ( BuildTxt (..)
    , parseBuildTxt
    , renderBuildTxt
    , buildField
    ) where

import Data.Foldable (toList)
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Release.Spec (BuildTxtSpec (..))


-- | A parsed file.
data BuildTxt = BuildTxt
    { header :: [Text]
    , fields :: [(Text, Text)]
    -- ^ In the spec's order.
    }
    deriving stock (Eq, Show)


-- | Read a file: the header lines, then exactly the spec's fields in its
-- order, and nothing after. CRLF and LF line ends are both read.
parseBuildTxt :: BuildTxtSpec -> Text -> Either Text BuildTxt
parseBuildTxt spec text
    | length header /= count = Left $ "BUILD.txt has fewer than " <> T.pack (show count) <> " header lines"
    | otherwise = BuildTxt header <$> fieldsIn (toList spec.fields) rest
  where
    count = fromIntegral spec.headerLines
    (header, rest) = splitAt count $ map (T.dropWhileEnd (== '\r')) $ T.lines text
    fieldsIn [] [] = Right []
    fieldsIn [] (extra : _) = Left $ "BUILD.txt has a line after its fields: " <> extra
    fieldsIn (name : _) [] = Left $ "BUILD.txt has no " <> name <> " field"
    fieldsIn (name : names) (line : lines') = case T.stripPrefix (name <> ": ") line of
        Just value -> ((name, value) :) <$> fieldsIn names lines'
        Nothing -> Left $ "BUILD.txt: expected the " <> name <> " field, found: " <> line


-- | Write a file, every line ending in CRLF.
renderBuildTxt :: BuildTxt -> Text
renderBuildTxt file = T.concat [line <> "\r\n" | line <- file.header <> [name <> ": " <> value | (name, value) <- file.fields]]


-- | A field's value.
buildField :: Text -> BuildTxt -> Maybe Text
buildField name file = lookup name file.fields
