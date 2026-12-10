{- | What an install-play.sh build's @BUILD.txt@ says, and whether the
played install is play's build.
-}
module LarpTools.Publish.InstallBuild
    ( InstallBuild (..)
    , BuildState (..)
    , parseInstallBuild
    , judgeBuild
    , judgeInstall
    ) where

import Data.Maybe (isNothing)
import Data.Text (Text)

import Data.Text qualified as T

import LarpTools.Forge.Types (BranchName (..), Sha, mkSha, renderSha)
import LarpTools.Release.Sha256 (Sha256, parseSha256, renderSha256)


-- | What an install-play.sh @BUILD.txt@ says: the branch and commit
-- built, and the @larp.exe@ it installed.
data InstallBuild = InstallBuild
    { builtBranch :: BranchName
    , builtFrom :: Sha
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
        | "larp" : branch : sha : state : "-" : "built" : _ <- T.words line1
        , Right builtFrom <- mkSha sha
        , T.length sha == 40 ->
            Right
                InstallBuild
                    { builtBranch = BranchName branch
                    , builtFrom
                    , buildState = if state == "clean" then Clean else Unclean state
                    , recordedExe = case [h | l <- rest, Just h <- [T.stripPrefix "bin/larp.exe SHA-256 " l]] of
                        h : _ -> either (const Nothing) Just $ parseSha256 (T.toLower h)
                        [] -> Nothing
                    , firstLine = line1
                    }
    line1 : _ -> Left $ "BUILD.txt's first line is not 'larp <branch> <sha> clean - built ...': " <> line1
    [] -> Left "BUILD.txt is empty"


-- | The install is a build of a commit: clean, its exe (hashed now) the
-- one recorded.
judgeBuild :: InstallBuild -> Sha256 -> Either Text ()
judgeBuild build now
    | Unclean how <- build.buildState = Left $ "the played build is " <> how <> " (built with uncommitted changes); refusing"
    | isNothing build.recordedExe = Left "BUILD.txt has no 'bin/larp.exe SHA-256' line"
    | build.recordedExe /= Just now =
        Left $
            "the installed bin/larp.exe SHA-256 is "
                <> renderSha256 now
                <> ", not the "
                <> maybe "" renderSha256 build.recordedExe
                <> " BUILD.txt recorded"
    | otherwise = Right ()


-- | The install is play's build: 'judgeBuild', and its commit's tree
-- play's (the last argument).
judgeInstall :: BranchName -> Sha -> InstallBuild -> Sha256 -> Bool -> Either Text ()
judgeInstall branch commit build now sameTree
    | Left why <- judgeBuild build now = Left why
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
