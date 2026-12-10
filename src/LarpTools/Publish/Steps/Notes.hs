-- | @publish notes@: the release body.
module LarpTools.Publish.Steps.Notes
    ( stepNotes
    ) where

import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (throwE)
import Data.Bifunctor (first)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Text (Text)
import System.FilePath ((</>))

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Files (hashFile, pathExists, readBytes, writeBytes)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.Facts (Change (..), Extra (..), Facts (..), Switch (..), SwitchKind (..))
import LarpTools.Publish.Internal (Run, Steps, fileOp, loadState, ownWords, readFacts, refuseAll, refuseLeft, utf8)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.Notes (Rendering (..), describeNotesError, notesBody)
import LarpTools.Publish.PlayList (Names (..))
import LarpTools.Publish.PublicText (termProblems)
import LarpTools.Publish.State (Inputs (..), Packaged (..), State (..), stateNames, stateTestBuild, stateTesting)
import LarpTools.Publish.Types (PublishInput (..), PublishSettings (..))


-- | @notes@: the release body, its public text checked.
stepNotes :: (Steps es) => PublishInput -> Run es [Text]
stepNotes input = do
    let s = input.settings
    state <- loadState input
    packaged <- maybe (throwE $ Refused "no zip in the out folder; run the package step first") pure (state.inputs >>= (.packaged))
    let names = stateNames state
        zipPath = s.out </> T.unpack names.zipName
    zipThere <- lift $ pathExists zipPath
    unless zipThere $ throwE $ Refused "no zip in the out folder; run the package step first"
    facts <- readFacts s
    template <- utf8 s.templateFile =<< fileOp (readBytes s.templateFile)
    let leadFile = s.out </> "inputs" </> "lead.md"
    hasLead <- lift $ pathExists leadFile
    lead <- if hasLead then Just <$> (utf8 leadFile =<< fileOp (readBytes leadFile)) else pure Nothing
    zipSha <- fileOp $ hashFile zipPath
    let rendering =
            Rendering
                { site = s.site
                , facts
                , testing = stateTesting state
                , template
                , zipName = names.zipName
                , exeSha = packaged.exeSha
                , officialZip = packaged.officialZip
                , tester = stateTestBuild state
                }
    body <- refuseLeft $ first describeNotesError $ notesBody rendering lead zipSha
    refuseAll $
        termProblems s.site.web s.terms "notes.md" body
            <> concat [ownWords s what text | (what, text) <- ownTexts template lead facts]
    let path = s.out </> "notes.md"
    fileOp $ writeBytes path (TE.encodeUtf8 body) False
    pure ["notes: " <> T.pack path]


-- | Our own words in a release: the template, the lead, the switches'
-- texts, our commits' subjects.
ownTexts :: Text -> Maybe Text -> Facts -> [(Text, Text)]
ownTexts template lead facts =
    [("the install template", template)]
        <> [("the lead", l) | Just l <- [lead]]
        <> concat [switchTexts sw | sw <- facts.switches]
        <> concat [changeTexts c | c <- facts.changes]
  where
    switchTexts sw = case sw.kind of
        Undo area -> [("the switch for " <> sw.variable, area)]
        Try what watch -> [("the switch for " <> sw.variable, what <> " " <> watch)]
    changeTexts = \case
        ExtraChange subjects -> [("an extra change's subject", subject) | subject <- toListNE subjects]
        PullChange {extra = Just (Plus subject)} -> [("a line's subject", subject)]
        _ -> []
    toListNE (x :| xs) = x : xs
