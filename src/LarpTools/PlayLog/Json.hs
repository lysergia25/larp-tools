{- | How the play-log report's records become JSON: objects of their
fields under snake_case names (the printer sorts the keys); a missing
value is @null@.
-}
module LarpTools.PlayLog.Json
    ( recordJson
    , wordJson
    ) where

import Data.Aeson (GToJSON', Options (..), Value, Zero, camelTo2, defaultOptions, genericToJSON)
import Data.Text (Text)
import GHC.Generics (Generic, Rep)

import Data.Aeson qualified as Aeson


-- | A record as a JSON object.
recordJson :: (Generic a, GToJSON' Value Zero (Rep a)) => a -> Value
recordJson = genericToJSON defaultOptions {fieldLabelModifier = camelTo2 '_', omitNothingFields = False}


-- | A closed value as its word.
wordJson :: Text -> Value
wordJson = Aeson.String
