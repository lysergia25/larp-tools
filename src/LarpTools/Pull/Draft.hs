{- | Draft pull requests. GitHub keeps a draft flag, set when the pull
request is opened and cleared by GraphQL's
@markPullRequestReadyForReview@. Forgejo has none: a pull request is a
draft ("work in progress") when its title starts with one of the
instance's prefixes, by default @WIP:@ and @[WIP]@, compared without
case (@modules/setting/repository.go@, @models/issues/pull.go@
@HasWorkInProgressPrefix@). Its @draft@ field is that reading of the
title. The tool marks drafts with 'draftMark' and knows the default
prefixes only; a read-back of @draft@ catches an instance configured
otherwise.
-}
module LarpTools.Pull.Draft
    ( draftMark
    , draftPrefixes
    , draftTitle
    , storedTitle
    , hasDraftPrefix
    , readyTitle
    ) where

import Data.Maybe (listToMaybe)
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Forge.Kind (ForgeKind (..))


-- | What 'draftTitle' puts before a title.
draftMark :: Text
draftMark = "WIP: "


-- | Forgejo's default work-in-progress prefixes.
draftPrefixes :: [Text]
draftPrefixes = ["WIP:", "[WIP]"]


-- | A title the forge reads as a draft.
draftTitle :: Text -> Text
draftTitle title = draftMark <> title


-- | The title the forge keeps for a new pull request, a draft or not: on
-- Forgejo a draft's title carries 'draftMark'; GitHub keeps a draft flag
-- and the title as given.
storedTitle :: ForgeKind -> Bool -> Text -> Text
storedTitle kind draft title = case kind of
    Forgejo | draft -> draftTitle title
    _ -> title


-- | Whether a title starts with a default prefix, as the forge checks:
-- both upper-cased, then compared.
hasDraftPrefix :: Text -> Bool
hasDraftPrefix title = any ((`T.isPrefixOf` T.toUpper title) . T.toUpper) draftPrefixes


-- | The title without its prefix and the spaces after it; 'Nothing' when
-- it has no default prefix.
readyTitle :: Text -> Maybe Text
readyTitle title =
    listToMaybe
        [ T.stripStart $ T.drop (T.length prefix) title
        | prefix <- draftPrefixes
        , T.toUpper (T.take (T.length prefix) title) == T.toUpper prefix
        ]
