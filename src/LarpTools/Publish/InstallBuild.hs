{- | What an install-play.sh build's @BUILD.txt@ says, and whether the
played install is play's build.
-}
module LarpTools.Publish.InstallBuild
    ( InstallBuild (..)
    , BuildState (..)
    , parseInstallBuild
    , judgeInstall
    ) where

import Data.Maybe (isNothing)
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Forge.Types (BranchName (..), Sha, mkSha, renderSha)
import LarpTools.Release.Sha256 (Sha256, parseSha256, renderSha256)


-- | What an install-play.sh @BUILD.txt@ says: the commit built, and the
-- @larp.exe@ it installed.
data InstallBuild = InstallBuild
    { builtFrom :: Sha
    , buildState :: BuildState
    , recordedExe :: Maybe Sha256
    , firstLine :: Text
    }
    deriving stock (Eq, Show)


-- | Whether a build had uncommitted changes, as its @BUILD.txt@ says.
data BuildState
    = Clean
    | -- | Not clean: the word the file gives (such as @dirty:abc@).
      Unclean Text
    deriving stock (Eq, Show)


-- | Read an install's @BUILD.txt@: its first line is
-- @larp <branch> <sha> <state> - built ...@; a line
-- @bin/larp.exe SHA-256 <hex>@ records the exe.
parseInstallBuild :: Text -> Either Text InstallBuild
parseInstallBuild text = case T.lines text of
    line1 : rest
        | "larp" : _ : sha : state : "-" : "built" : _ <- T.words line1
        , Right builtFrom <- mkSha sha
        , T.length sha == 40 ->
            Right
                InstallBuild
                    { builtFrom
                    , buildState = if state == "clean" then Clean else Unclean state
                    , recordedExe = case [h | l <- rest, Just h <- [T.stripPrefix "bin/larp.exe SHA-256 " l]] of
                        h : _ -> either (const Nothing) Just $ parseSha256 (T.toLower h)
                        [] -> Nothing
                    , firstLine = line1
                    }
    line1 : _ -> Left $ "BUILD.txt's first line is not 'larp <branch> <sha> clean - built ...': " <> line1
    [] -> Left "BUILD.txt is empty"


-- | The install is play's build: clean, its exe the one recorded, its
-- commit's tree play's (the last argument).
judgeInstall :: BranchName -> Sha -> InstallBuild -> Sha256 -> Bool -> Either Text ()
judgeInstall branch commit build now sameTree
    | Unclean how <- build.buildState = Left $ "the played build is " <> how <> " (built with uncommitted changes); refusing"
    | isNothing build.recordedExe = Left "BUILD.txt has no 'bin/larp.exe SHA-256' line"
    | build.recordedExe /= Just now =
        Left $
            "the installed bin/larp.exe SHA-256 is "
                <> renderSha256 now
                <> ", not the "
                <> maybe "" renderSha256 build.recordedExe
                <> " BUILD.txt recorded"
    | not sameTree =
        Left $
            "the played build's tree ("
                <> renderSha build.builtFrom
                <> ") is not "
                <> branch.unBranchName
                <> "'s tree ("
                <> renderSha commit
                <> "); play changed since it was installed"
    | otherwise = Right ()
