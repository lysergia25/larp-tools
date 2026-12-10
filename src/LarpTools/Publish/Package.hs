{- | What the snapshot's UPDATE zip holds, decided from what is there:
upstream's layout (@Larp/@ and @INSTALL-UPDATE.txt@), with

- @Larp/bin/larp.exe@ from the played install;
- @Larp/bin/shader-replace/@ from the base release's UPDATE zip as it
  is (official compiled shaders), or from the played install with the
  text files (@.views@, @.interface@) in CRLF like upstream's (built);
- @Larp/linux/@ and @Larp/docs/linux.md@ from the snapshot, modes kept;
  @LICENSE.txt@ and @controls.example.ini@ from it in CRLF;
- upstream's packaging files (the spec's @packaging@) from the base
  release's own UPDATE zip;
- our @Larp/BUILD.txt@ and @INSTALL-UPDATE.txt@.

The zip made is then checked: those two top-level entries only, and no
@.dll@, @.pdb@ or third-party folder ('checkListing').
-}
module LarpTools.Publish.Package
    ( Source (..)
    , Entry (..)
    , PackageFacts (..)
    , planPackage
    , checkListing
    , toCrlf
    ) where

import Data.ByteString (ByteString)
import Data.List (isPrefixOf, nub, sort)
import Data.Text (Text)
import System.FilePath ((</>))

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE

import LarpTools.Forge.Types (Sha)
import LarpTools.Publish.State (Shaders (..))
import LarpTools.Repo (TreeFile (..))


-- | Where an entry's bytes come from.
data Source
    = -- | A file on disk; copied with its permissions unless made CRLF.
      FromDisk FilePath
    | -- | A file in a commit.
      FromRepo Sha Text
    | -- | Made here.
      Made ByteString
    deriving stock (Eq, Show)


-- | One file of the zip.
data Entry = Entry
    { dest :: Text
    -- ^ Its path in the zip.
    , source :: Source
    , crlf :: Bool
    -- ^ Every line ends in CRLF.
    , executable :: Bool
    -- ^ For a file not from disk.
    }
    deriving stock (Eq, Show)


-- | What the plan reads.
data PackageFacts = PackageFacts
    { packaging :: [Text]
    -- ^ The spec's packaging files, under @Larp/@.
    , baseDir :: FilePath
    -- ^ The base release's UPDATE zip, unpacked.
    , baseFiles :: [FilePath]
    -- ^ Every file there, relative.
    , playDir :: FilePath
    -- ^ The played install.
    , builtShaders :: [FilePath]
    -- ^ Every file under its @bin/shader-replace/@, relative to that.
    , shaders :: Shaders
    , commit :: Sha
    -- ^ The snapshot (the inputs commit).
    , linuxFiles :: [TreeFile]
    -- ^ @linux/@ and @docs/linux.md@ in it.
    , buildFile :: Text
    -- ^ Our @Larp/BUILD.txt@.
    , installFile :: Text
    -- ^ Our @INSTALL-UPDATE.txt@.
    }
    deriving stock (Eq, Show)


-- | The zip's files, or what is missing.
planPackage :: PackageFacts -> Either Text [Entry]
planPackage f = do
    packagingEntries <- traverse packagingEntry f.packaging
    shaderEntries <- case f.shaders of
        Official -> case [p | p <- f.baseFiles, officialDir `isPrefixOf` p] of
            [] -> Left "the base zip has no Larp/bin/shader-replace/: no official compiled shaders to keep"
            found -> Right [disk (T.pack p) (f.baseDir </> p) False | p <- found]
        Built ->
            Right
                [ disk ("Larp/bin/shader-replace/" <> T.pack p) (f.playDir </> "bin" </> "shader-replace" </> p) (textShader p)
                | p <- f.builtShaders
                ]
    pure $
        packagingEntries
            <> shaderEntries
            <> [Entry {dest = "Larp/" <> t.path, source = FromRepo f.commit t.path, crlf = False, executable = t.executable} | t <- f.linuxFiles]
            <> [ Entry {dest = "Larp/LICENSE.txt", source = FromRepo f.commit "LICENSE", crlf = True, executable = False}
               , Entry {dest = "Larp/controls.example.ini", source = FromRepo f.commit "docs/controls.example.ini", crlf = True, executable = False}
               , disk "Larp/bin/larp.exe" (f.playDir </> "bin" </> "larp.exe") False
               , Entry {dest = "Larp/BUILD.txt", source = Made (encode f.buildFile), crlf = False, executable = False}
               , Entry {dest = "INSTALL-UPDATE.txt", source = Made (encode f.installFile), crlf = False, executable = False}
               ]
  where
    officialDir = "Larp/bin/shader-replace/"
    packagingEntry name
        | T.unpack ("Larp/" <> name) `elem` f.baseFiles = Right $ disk ("Larp/" <> name) (f.baseDir </> "Larp" </> T.unpack name) False
        | otherwise = Left $ "the base zip has no Larp/" <> name
    disk dest path crlf = Entry {dest, source = FromDisk path, crlf, executable = False}
    textShader p = any (`T.isSuffixOf` T.pack p) [".views", ".interface"]
    encode = TE.encodeUtf8


-- | The zip's entries are upstream's layout: only @INSTALL-UPDATE.txt@
-- and @Larp/@ at the top, no @.dll@ or @.pdb@, nothing under
-- @Larp/bin/dlss@, @fsr@ or @D3D12@.
checkListing :: [Text] -> Either Text ()
checkListing entries
    | roots /= ["INSTALL-UPDATE.txt", "Larp"] = Left $ "zip top level is '" <> T.unwords roots <> "', not Larp/ and INSTALL-UPDATE.txt"
    | not (null bad) = Left $ "zip holds files it must not: " <> T.unwords bad
    | otherwise = Right ()
  where
    roots = sort $ nub $ map (T.takeWhile (/= '/')) entries
    bad = [e | e <- entries, any (`T.isSuffixOf` e) [".dll", ".pdb"] || any (`T.isPrefixOf` e) ["Larp/bin/dlss/", "Larp/bin/fsr/", "Larp/bin/D3D12/"]]


-- | Every line ending in CRLF, as @sed 's/\\r*$/\\r/'@ did: each line's
-- trailing carriage returns become one; a last line without a newline
-- stays without one.
toCrlf :: ByteString -> ByteString
toCrlf bytes = BS.intercalate "\n" $ zipWith fixLine [1 :: Int ..] pieces
  where
    pieces = BS.split 10 bytes
    count = length pieces
    fixLine i piece
        | i == count && BS.null piece = piece
        | otherwise = BS.dropWhileEnd (== 13) piece <> "\r"
