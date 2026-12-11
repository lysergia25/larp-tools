{- | What every @publish@ step shares: the effects a step may use, the
step's monad (an error stops it), reading and writing the state the steps
leave in the out folder, the rules the flags follow against that state,
turning each effect's failure into a 'PublishError', and the check on our
own words that two steps make. Only
"LarpTools.Publish" and its modules use it.
-}
module LarpTools.Publish.Internal
    ( -- * The step's monad
      Steps
    , Run

      -- * The state and the flags
    , loadState
    , flagRules
    , writeState
    , readFacts

      -- * Effects' failures as the step's
    , git
    , gitWrite
    , fileOp
    , archive
    , absent
    , resolved
    , refuseLeft
    , refuseAll
    , utf8
    , showId
    , ownWords
    , testStore
    ) where

import Control.Monad (unless)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Except (ExceptT (..), throwE)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Effectful (Eff, (:>))
import System.FilePath ((</>))

import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Archive (Archive, ArchiveFailure, describeArchiveFailure)
import LarpTools.Files (FileFailure, Files, describeFileFailure, pathExists, readBytes, writeBytes)
import LarpTools.Forge.Effect.Downloads (Downloads)
import LarpTools.Forge.Effect.PackageWrites (PackageWrites)
import LarpTools.Forge.Effect.Packages (Packages)
import LarpTools.Forge.Effect.Pulls (Pulls)
import LarpTools.Forge.Effect.RefWrites (RefWrites)
import LarpTools.Forge.Effect.Refs (Refs)
import LarpTools.Forge.Effect.ReleaseWrites (ReleaseWrites)
import LarpTools.Forge.Effect.Releases (Releases)
import LarpTools.Forge.Error (ApiFailure (..), describeApiFailure)
import LarpTools.Forge.Release (ReleaseId (..))
import LarpTools.Forge.Types (Login (..), Owner (..), RepoRef (..))
import LarpTools.Git (Git, GitFailure, describeGitFailure)
import LarpTools.Publish.Error (PublishError (..))
import LarpTools.Publish.Facts (Facts, decodeFacts)
import LarpTools.Publish.Markup (Site (..))
import LarpTools.Publish.PublicText (ownWordProblems)
import LarpTools.Publish.State (Play (..), State (..), TesterOf (..), UpdateOf (..), parseState, renderState)
import LarpTools.Publish.Step (Step (..))
import LarpTools.Publish.Tester (testerNameText)
import LarpTools.Publish.Types (PublishFlags (..), PublishInput (..), PublishSettings (..))
import LarpTools.Repo (Repo, RepoWrites)
import LarpTools.TestStore (TestStore (..))


-- | The effects the steps use.
type Steps es =
    ( Repo :> es
    , RepoWrites :> es
    , Files :> es
    , Archive :> es
    , Pulls :> es
    , Refs :> es
    , Releases :> es
    , ReleaseWrites :> es
    , Packages :> es
    , PackageWrites :> es
    , RefWrites :> es
    , Downloads :> es
    , Git :> es
    )


-- | A step: an error stops it.
type Run es a = ExceptT PublishError (Eff es) a


-- | The state the check step left, with the flags' rules checked.
loadState :: (Steps es) => PublishInput -> Run es State
loadState input = do
    let path = input.settings.out </> "publish.env"
    exists <- lift $ pathExists path
    unless exists $ throwE $ Refused $ "no " <> T.pack path <> "; run the check step first"
    text <- utf8 path =<< fileOp (readBytes path)
    state <- either (throwE . Broken . ("publish.env: " <>)) pure $ parseState text
    refuseLeft $ flagRules input.step input.flags state
    pure state


-- | This run's @--update@, @--unplayed@ and @--tester@ against the
-- state: a later step may say them only for a snapshot the check step
-- made so, and push and release (public) must say them for one; a test
-- build's steps say its name, and only a test build is uploaded.
flagRules :: Step -> PublishFlags -> State -> Either Text ()
flagRules step flags state
    | (testerNameText <$> flags.tester) /= (testerNameText . (.name) <$> state.tester) =
        Left $ case state.tester of
            Nothing -> "--tester, but the check step ran without it: this snapshot is for a release"
            Just t -> "the check step made the test build " <> testerNameText t.name <> ": say --tester " <> testerNameText t.name <> " to every step"
    | step == UploadStep && isNothing state.tester = Left "upload is a test build's step; this snapshot is for a release"
    | step `elem` [NotesStep, PushStep, ReleaseStep] && isJust state.tester =
        Left "a test build has no notes, push or release step: run upload"
    | flags.update && isNothing state.update = Left "--update, but the check step ran without it: this snapshot makes a new release"
    | Just u <- state.update
    , not flags.update
    , public =
        Left $ "the check step ran with --update: this updates release " <> showId u.releaseId <> "; say --update to " <> stepName <> " it as such"
    | flags.unplayed && state.play /= NotPlayed = Left "--unplayed, but the check step ran without it: this snapshot is of the played install"
    | state.play == NotPlayed && not flags.unplayed && public =
        Left $ "the check step ran with --unplayed: this snapshot was not tested locally; say --unplayed to " <> stepName <> " it as such"
    | otherwise = Right ()
  where
    public = step `elem` [PushStep, ReleaseStep]
    stepName = case step of
        PushStep -> "push"
        _ -> "release"


-- | Write the state for the later steps (@publish.env@).
writeState :: (Steps es) => PublishSettings -> State -> Run es ()
writeState s state = fileOp $ writeBytes (s.out </> "publish.env") (TE.encodeUtf8 $ renderState state) False


-- | The facts the inputs step left (@facts.json@).
readFacts :: (Steps es) => PublishSettings -> Run es Facts
readFacts s = do
    bytes <- fileOp $ readBytes (s.out </> "facts.json")
    either (throwE . Broken . ("facts.json: " <>) . T.pack) pure $ decodeFacts bytes


-- | A git read; its failure breaks the step, naming the git command.
git :: Text -> Eff es (Either GitFailure a) -> Run es a
git what call = ExceptT $ first (\e -> Broken $ "git " <> what <> ": " <> describeGitFailure e) <$> call


-- | A git write (a commit, a fetch, a push); its failure breaks the
-- step, naming what was being written.
gitWrite :: Text -> Eff es (Either GitFailure a) -> Run es a
gitWrite what call = ExceptT $ first (\e -> Broken $ what <> " failed: " <> describeGitFailure e) <$> call


-- | A file operation; its failure breaks the step.
fileOp :: Eff es (Either FileFailure a) -> Run es a
fileOp call = ExceptT $ first (Broken . describeFileFailure) <$> call


-- | A zip or unzip; its failure breaks the step.
archive :: Eff es (Either ArchiveFailure a) -> Run es a
archive call = ExceptT $ first (Broken . describeArchiveFailure) <$> call


-- | A read where 'NotFound' is an answer.
absent :: Eff es (Either ApiFailure a) -> Run es (Maybe a)
absent call =
    lift call >>= \case
        Right a -> pure $ Just a
        Left (NotFound _) -> pure Nothing
        Left other -> throwE $ Broken $ "cannot read the forge: " <> describeApiFailure other


-- | A value that must be there; when it is not, the step is refused
-- with the reason given.
resolved :: Text -> Maybe a -> Run es a
resolved why = maybe (throwE $ Refused why) pure


-- | A decision: its reason refuses the step.
refuseLeft :: Either Text a -> Run es a
refuseLeft = either (throwE . Refused) pure


-- | Public-text problems: any refuses the step, all named.
refuseAll :: [Text] -> Run es ()
refuseAll = \case
    [] -> pure ()
    problems -> throwE $ Refused $ "public text: " <> T.intercalate "; " problems


-- | A file's bytes as text; not UTF-8 refuses the step, naming the file.
utf8 :: FilePath -> ByteString -> Run es Text
utf8 path bytes = either (const $ throwE $ Refused $ T.pack path <> " is not UTF-8") pure $ TE.decodeUtf8' bytes


-- | A release id as text.
showId :: ReleaseId -> Text
showId rid = T.pack $ show rid.unReleaseId


-- | Problems with our own words in a public text: the first person,
-- "game", our logins.
ownWords :: PublishSettings -> Text -> Text -> [Text]
ownWords s = ownWordProblems [s.owner, s.gitUser.unLogin, s.site.fork.owner.unOwner]


-- | Where the host keeps test builds ("LarpTools.TestStore").
testStore :: PublishSettings -> TestStore
testStore s = TestStore {forge = s.site.forge, baseUrl = s.baseUrl, fork = s.site.fork}
