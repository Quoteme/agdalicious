{-# LANGUAGE CPP #-}

-- | A mirror of the file system where open documents & parent folders are real copies of live
-- editor contents, and everything else is a symlink to original. For Unix, failing to symlink
-- results in copying editor contents to files as a fallback. For Windows, failing to symlink will
-- fallback to junctions for directories, hardlinks for files, and copying as a final fallback.
--
-- Agda only reads files from disk, so in order to have unsaved changes reflected in the LSP, this
-- shadow directory is required.
module Agdalicious.Shadow (Shadow, with, path, unshadow, unshadowText, write, restore, remove) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (unless, when)
import Data.Char (isAlpha, toLower, toUpper)
import Data.List (isPrefixOf)
import Data.Text qualified as T
import Data.Text.IO.Utf8 qualified as T
import System.Directory
import System.FilePath
import System.Process (getCurrentPid)
#ifdef mingw32_HOST_OS
import System.Exit (ExitCode (..))
import System.Process (readCreateProcessWithExitCode, shell)
import System.Win32.HardLink (createHardLink)
#endif

-- | The contained `FilePath` is the root of the mirror directory.
--
-- E.g., If `/abs/path/to/file` is mirrored in `/tmp/agdalicious-1234/abs/path/to/file`, then the
-- `Shadow` contains the `FilePath` of `/tmp/agdalicious-1234/`.
newtype Shadow = Shadow FilePath

-- | Run with a fresh mirror, removed afterwards.
with :: (Shadow -> IO a) -> IO a
with = bracket create (\(Shadow dir) -> removePathForcibly dir)
  where
    create = do
      dir <- (</>) <$> getTemporaryDirectory <*> (("agdalicious-" <>) . show <$> getCurrentPid)
      let root = normalise dir
      removePathForcibly root
      createDirectory root
      pure (Shadow root)

-- | The mirror's copy of an absolute path.
--
-- The drive (or UNC share) is encoded as the first components under the
-- shadow root, so the mapping works on both POSIX and Windows.
path :: Shadow -> FilePath -> FilePath
path (Shadow dir) f =
  let (key, parts) = splitVolume f
  in dir </> joinPath (key ++ parts)

-- | Map a path in the mirror back to the original path. Returns `Nothing` if
-- the path is not under the shadow root or does not have a shadow volume
-- prefix.
unshadow :: Shadow -> FilePath -> Maybe FilePath
unshadow (Shadow dir) p = do
  rel <- relativeInside dir p
  decodeVolume rel

-- | Replaces all mirror paths in human-readable prose back into original paths.
unshadowText :: Shadow -> T.Text -> T.Text
unshadowText (Shadow dir) = replaceText (T.pack dir)
  where
#ifndef mingw32_HOST_OS
    replaceText root = replaceAll False (root <> "/root/") "/"
#else
    replaceText root txt = foldl replaceMirroredPathUsingSeparator txt ['\\', '/']
      where
        -- repeated for paths using `\` and `/` separators independently
        replaceMirroredPathUsingSeparator t sep =
          let shadowRoot = if sep == '\\' then root else T.map normalizeSlash root
              s = T.singleton sep
              withDrive = foldl (replaceDrive shadowRoot s) t ['A' .. 'Z']
          in replaceUnc shadowRoot s withDrive
        normalizeSlash c = if c == '\\' || c == '/' then '/' else c
        replaceDrive shadowRoot sep acc letter =
          replaceAll True (shadowRoot <> sep <> T.singleton letter <> sep) (T.singleton letter <> ":" <> sep) acc
        replaceUnc shadowRoot sep = go
          where
            needle = shadowRoot <> sep <> "unc" <> sep
            go haystack =
              let (before, rest) = breakOn True needle haystack
              in if T.null rest
                   then haystack
                   else
                     let after = T.drop (T.length needle) rest
                         (server, r1) = T.break (== sepChar sep) after
                         r1' = T.drop 1 r1
                         (share, r2) = T.break (== sepChar sep) r1'
                     in if T.null r1 || T.null share
                          then before <> rest
                          else before <> sep <> sep <> server <> sep <> share <> go r2
        sepChar = T.head
#endif

-- | Write `content` to mirrored file in shadow directory.
write :: Shadow -> FilePath -> T.Text -> IO ()
write shadow filePath content = do
  p <- guarded shadow filePath
  expand shadow (takeDirectory (normalise filePath))
  removePathForcibly p -- the link: never write through to the original
  T.writeFile p content

-- | Point the mirror's copy of a file back at the original via symlink (or fallback)
restore :: Shadow -> FilePath -> IO ()
restore shadow filePath = do
  p <- guarded shadow filePath
  expand shadow (takeDirectory (normalise filePath))
  removePathForcibly p
  linkFile (normalise filePath) p

-- | Remove a file that is only in the mirror.
remove :: Shadow -> FilePath -> IO ()
remove shadow filePath = guarded shadow filePath >>= removePathForcibly

-- | Refuse to touch anything outside the mirror.
guarded :: Shadow -> FilePath -> IO FilePath
guarded s@(Shadow dir) f =
  let p = path s f
  in case relativeInside dir p of
       Just (_ : _) -> pure p
       _ -> ioError . userError $ "Agdalicious.Shadow: refusing path outside the mirror: " ++ show p

-- | Make the mirror's copy of a directory (and its parents) real.
expand :: Shadow -> FilePath -> IO ()
expand s d0 = do
  let d = normalise d0
      (key, parts) = splitVolume d
      root = volumeRoot key
  ensureVolumeRoot s root
  mapM_ (ensureDirectory s) (drop 1 (scanl (</>) root parts))

ensureVolumeRoot :: Shadow -> FilePath -> IO ()
ensureVolumeRoot s root = do
  let copy = path s root
  exists <- doesDirectoryExist copy
  unless exists $ do
    createDirectoryIfMissing True copy
    mirror root copy

ensureDirectory :: Shadow -> FilePath -> IO ()
ensureDirectory s d = do
  let copy = path s d
  isLink <- pathIsSymbolicLink copy
  when isLink $ do
    removeDirectoryLink copy
    createDirectory copy
    mirror d copy

-- | Fill @copy@ with links to the entries of @orig@. A @_build@ directory
-- (Agda's interface files) is left out: Agda makes its own in the mirror, so
-- the interfaces of the mirror's files never end up in the original.
mirror :: FilePath -> FilePath -> IO ()
mirror orig copy = do
  entries <- listDirectory orig
  mapM_ linkEntry (filter (/= "_build") entries)
  where
    linkEntry e = do
      let src = orig </> e
          dst = copy </> e
      isDir <- doesDirectoryExist src
      if isDir then linkDirectory src dst else linkFile src dst

-- | Link a directory in the mirror to its original, falling back to a
-- Windows junction when symbolic links need privileges the user lacks.
linkDirectory :: FilePath -> FilePath -> IO ()
linkDirectory target link = do
  result <- try (createDirectoryLink target link) :: IO (Either IOException ())
  case result of
    Right () -> pure ()
    Left err -> fallbackDirectoryLink target link err

-- | Link a file in the mirror to its original, falling back to a hard link
-- or copy when symbolic links are unavailable.
linkFile :: FilePath -> FilePath -> IO ()
linkFile target link = do
  result <- try (createFileLink target link) :: IO (Either IOException ())
  case result of
    Right () -> pure ()
    Left _ -> fallbackFileLink target link

#ifndef mingw32_HOST_OS
fallbackDirectoryLink :: FilePath -> FilePath -> IOException -> IO ()
fallbackDirectoryLink _ _ = ioError

fallbackFileLink :: FilePath -> FilePath -> IO ()
fallbackFileLink = copyFile
#else
fallbackDirectoryLink :: FilePath -> FilePath -> IOException -> IO ()
fallbackDirectoryLink target link _ = do
  let quote p = "\"" ++ p ++ "\""
      cmd = "mklink /J " ++ quote link ++ " " ++ quote target
  (code, _, errOut) <- readCreateProcessWithExitCode (shell cmd) ""
  case code of
    ExitSuccess -> pure ()
    _ ->
      ioError . userError $
        "Agdalicious.Shadow: cannot create a directory link for " ++ show target ++ ": " ++ errOut

fallbackFileLink :: FilePath -> FilePath -> IO ()
fallbackFileLink target link = do
  result <- try (createHardLink target link) :: IO (Either IOException ())
  case result of
    Right () -> pure ()
    Left _ -> copyFile target link
#endif

-- * Portable path mapping

-- | Split an absolute path into a (volume components, path components) of volume (drive/UNC share,
-- or a single POSIX root) and the components below that volume root.
--
-- Volume components is `["root"]` for POSIX, drive letter e.g. `["C"]` for windows drive, or
-- `["unc", "server", "share"]` for a UNC share path like `\\fileserver\share` or
-- `\\?\UNC\fileserver\share`.
splitVolume :: FilePath -> ([FilePath], [FilePath])
splitVolume p =
#ifndef mingw32_HOST_OS
  (["root"], clean (filter (\c -> c /= "/" && c /= "\\" && not (null c)) (splitDirectories (normalise p))))
#else
  let normalized = stripExtended (normalise p)
  in if "\\\\" `isPrefixOf` normalized
       then
         let rest = drop 2 normalized
             (server, r1) = break isPathSeparator rest
             r1' = dropWhile isPathSeparator r1
             (share, r2) = break isPathSeparator r1'
         in (["unc", server, share], clean (splitDirectories (dropWhile isPathSeparator r2)))
       else case normalized of
         (d : ':' : sep : rest) | isAlpha d && isPathSeparator sep ->
           ([[toUpper d]], clean (splitDirectories rest))
         _ -> (["root"], clean (splitDirectories (dropWhile isPathSeparator normalized)))
#endif

-- | The original path of a volume root.
volumeRoot :: [FilePath] -> FilePath
volumeRoot = \case
#ifndef mingw32_HOST_OS
  _ -> "/"
#else
  [drive] -> drive ++ ":\\"
  ("unc" : server : share : _) -> "\\\\" ++ server ++ "\\" ++ share ++ "\\"
  _ -> "\\"
#endif

-- | Remove embedded @.@ and @..@ components so a mapped path cannot escape
-- the shadow root.
clean :: [FilePath] -> [FilePath]
clean = reverse . foldl step [] . filter (\c -> not (null c) && c /= ".")
  where
    step [] ".." = []
    step (_ : xs) ".." = xs
    step acc c = c : acc

#ifndef mingw32_HOST_OS
stripExtended :: FilePath -> FilePath
stripExtended = id
#endif

#ifdef mingw32_HOST_OS
stripExtended :: FilePath -> FilePath
stripExtended p
  | "\\\\?\\UNC\\" `isPrefixOf` p = "\\\\" ++ drop 8 p
  | "\\\\?\\" `isPrefixOf` p = drop 4 p
  | otherwise = p
#endif

-- | All components of a path, including those naming its volume.
fullComponents :: FilePath -> [FilePath]
fullComponents p = let (key, parts) = splitVolume p in key ++ parts

-- | If @p@ is under @root@, the components of @p@ relative to @root@.
relativeInside :: FilePath -> FilePath -> Maybe [FilePath]
relativeInside root p =
  let rc = fullComponents root
      pc = fullComponents p
  in if length pc >= length rc && and (zipWith sameComponent rc pc)
       then Just (drop (length rc) pc)
       else Nothing

sameComponent :: FilePath -> FilePath -> Bool
#ifndef mingw32_HOST_OS
sameComponent a b = a == b
#else
sameComponent a b = map toLower a == map toLower b
#endif

decodeVolume :: [FilePath] -> Maybe FilePath
#ifndef mingw32_HOST_OS
decodeVolume ("root" : rest) = Just ("/" ++ joinPath rest)
decodeVolume _ = Nothing
#else
decodeVolume ([c] : rest)
  | isAlpha c = Just (toUpper c : ':' : '\\' : joinPath rest)
decodeVolume (vol : server : share : rest)
  | map toLower vol == "unc" =
      Just ("\\\\" ++ server ++ "\\" ++ share ++ (if null rest then "" else "\\" ++ joinPath rest))
decodeVolume _ = Nothing
#endif

-- * Text replacement

-- | Replace every occurrence of a needle, optionally case-insensitively.
replaceAll :: Bool -> T.Text -> T.Text -> T.Text -> T.Text
replaceAll ci needle replacement = go
  where
    go h =
      let (before, rest) = breakOn ci needle h
      in if T.null rest
           then h
           else before <> replacement <> go (T.drop (T.length needle) rest)

-- | @breakOn caseInsensitive needle haystack@ returns a tuple `(before, rest)` of the text before
-- the first occurrence and the remainder starting at the occurrence. Needle matching is
-- case-insensitive if @caseInsensitive@ is 'True'.
breakOn :: Bool -> T.Text -> T.Text -> (T.Text, T.Text)
breakOn caseInsensitive needle haystack =
  let haystack' = if caseInsensitive then T.toLower haystack else haystack
      needle' = if caseInsensitive then T.toLower needle else needle
      (before, _) = T.breakOn needle' haystack'
      n = T.length before
  in (T.take n haystack, T.drop n haystack)
