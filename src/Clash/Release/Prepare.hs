module Clash.Release.Prepare
  ( prepare, check, detect, ensureReady, ensureTag, notes, nextVersions, parseVersion ) where

import Clash.Release.Config
import Clash.Release.Manifest (bumpFiles, checkLinks)
import Clash.Release.Types
import Control.Exception (bracket_)
import Control.Monad (filterM, forM, forM_, unless, when)
import Data.Char (isDigit, isSpace, toLower)
import Data.List (dropWhileEnd, isInfixOf, isPrefixOf, nub)
import Data.Maybe (mapMaybe, listToMaybe)
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf8)
import qualified Distribution.PackageDescription as C
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.Parsec (simpleParsec)
import Distribution.Pretty (prettyShow)
import Distribution.Version (Version, mkVersion, versionNumbers)
import System.Directory
import System.FilePath ((</>), normalise)
import System.IO (readFile')
import System.IO.Temp (withSystemTempDirectory)
import System.Process (callProcess, readProcess)

git :: [String] -> IO String
git args = readProcess "git" args ""

parseVersion :: String -> Either String Version
parseVersion s
  | Just v <- simpleParsec s, prettyShow v == s, length (versionNumbers v) == 3 = Right v
  | otherwise = Left "Expected an A.B.C version without a v prefix"

-- PVP uses A.B for the major version and C for the minor.
nextVersions :: Version -> [Version]
nextVersions v = case versionNumbers v of
  [a,b,c] -> [mkVersion [a,b,c+1], mkVersion [a,b+1,0]]
  _ -> []

requireNext :: Version -> Version -> IO ()
requireNext old new = unless (new `elem` nextVersions old) $
  fail ("Expected the next minor or major version after " ++ prettyShow old
    ++ ". Choose from " ++ unwords (map prettyShow (nextVersions old)))

-- A single qlog highlight can contain its own headings, e.g. "## 2.0 migration".
-- A release title contains only its version and an optional date.
heading :: String -> Maybe String
heading ('#':'#':' ':rest) = case words (map toLower rest) of
  "unreleased":_ -> Just "unreleased"
  v:suffix | Right _ <- parseVersion v, dateSuffix suffix -> Just v
  _ -> Nothing
 where
  dateSuffix [] = True
  dateSuffix (sep:(c:_):_) | sep == "-" || sep == "--" = c == '*' || isDigit c
  dateSuffix (s:_) = "*" `isPrefixOf` s
heading _ = Nothing

changelog :: Release -> FilePath
changelog r = normalise (logRoot r </> "CHANGELOG.md")

readLog :: Release -> IO String
readLog r = do
  let path = changelog r
  link <- pathIsSymbolicLink path
  when link $ fail ("Expected a regular changelog: " ++ path)
  readFile' path

notes :: Release -> IO String
notes r = do
  ls <- lines <$> readLog r
  let v = prettyShow (releaseVersion r)
      hs = mapMaybe heading ls
      entry = dropWhile ((/= Just v) . heading) ls
      body = takeWhile ((== Nothing) . heading) (drop 1 entry)
      trim = dropWhileEnd isSpace . dropWhile isSpace
      content = trim (unlines body)
  unless (length (filter (==v) hs) == 1 && "unreleased" `notElem` hs &&
          not (null content) && not (any ("YYYY" `isInfixOf`) (take 1 entry)) &&
          listToMaybe hs == Just v) $
    fail ("Expected one finished changelog entry for " ++ v ++ " in " ++ changelog r)
  pure content

hasQlog :: Release -> IO Bool
hasQlog r = doesFileExist (logRoot r </> "changelog/config.yaml")

-- Git omits empty directories. Ignore .gitkeep and other dotfiles like qlog.
pending :: Release -> IO [FilePath]
pending r = withCurrentDirectory (logRoot r) $ do
  let dir = "changelog/entries"
  exists <- doesDirectoryExist dir
  if not exists then pure [] else do
    files <- listDirectory dir
    forM_ ("changelog" : dir : map (dir </>) files) $ \path -> do
      link <- pathIsSymbolicLink path
      when link $ fail ("Refusing a symlink at " ++ path)
    pure (filter (not . isPrefixOf ".") files)

qlog :: Release -> [String] -> IO ()
qlog r args = withCurrentDirectory (logRoot r) $ do
  link <- pathIsSymbolicLink "changelog/config.yaml"
  when link $ fail "Refusing a symlink at changelog/config.yaml"
  _ <- readProcess "qlog" args ""
  pure ()

check :: Release -> IO ()
check r = do
  entries <- pending r
  unless (null entries) $ qlog r ["check","--all"]
  -- A development branch can have a version ahead of the published notes.
  hs <- mapMaybe heading . lines <$> readLog r
  let versions = [v | h <- hs, Right v <- [parseVersion h]]
  when ("unreleased" `elem` hs) $
    fail "Move Unreleased notes into qlog entries"
  when (null versions && null entries) $ fail "Add a release heading or qlog entries for the first release"
  when (any (> releaseVersion r) versions) $ fail "Changelog is ahead of the package version"
  when (releaseVersion r `elem` versions) $ notes r >> pure ()

ensureReady :: Release -> IO ()
ensureReady r = do
  checkLinks r
  _ <- notes r
  entries <- pending r
  unless (null entries) $ fail "Collect pending qlog entries before releasing"

ensureTag :: Bool -> Release -> IO ()
ensureTag resume r = do
  let tag = releaseTag r
  present <- git ["tag", "--list", tag]
  unless (null present) $ do
    target <- git ["rev-parse","refs/tags/" ++ tag ++ "^{commit}"]
    here <- git ["rev-parse","HEAD"]
    unless (resume && target == here) $ fail ("Tag already exists: " ++ tag)

-- Compare against the previous push tip, including all commits of a rebase merge.
detect :: String -> [Release] -> IO (Maybe Release)
detect ref groups = do
  base <- takeWhile (/= '\n') <$> git ["rev-parse","--verify","--end-of-options",ref ++ "^{commit}"]
  callProcess "git" ["merge-base","--is-ancestor",base,"HEAD"]
  changed <- filterM (changedGroup base) groups
  case changed of
    [] -> pure Nothing
    [r] -> do
      ensureReady r
      ensureTag True r
      tagged <- git ["tag","--list",releaseTag r]
      pure (if null tagged then Just r else Nothing)
    _ -> fail "Release independent packages in separate pull requests"
 where
  changedGroup base r = do
    let previous path = git ["show",base ++ ":" ++ path]
        current = releaseVersion r
    old <- forM (packages r) $ \p -> do
      bytes <- encodeUtf8 . T.pack <$> previous (cabalFile p)
      g <- maybe (fail ("Invalid previous manifest: " ++ cabalFile p)) pure
           (parseGenericPackageDescriptionMaybe bytes)
      let pkg = C.package (C.packageDescription g)
      unless (C.pkgName pkg == name p) $ fail "Package name changed"
      pure (C.pkgVersion pkg)
    let orig = nub (foldr (:) [] old)
    before <- mapMaybe heading . lines <$> previous (changelog r)
    after <- mapMaybe heading . lines <$> readLog r
    let added = prettyShow current `notElem` before && prettyShow current `elem` after
    case orig of
      [v] | v == current -> do
              when (prettyShow v `elem` before && prettyShow v `notElem` after) $
                fail "The current release disappeared from the changelog"
              pure added
          | otherwise -> do
              requireNext v current
              unless added $ fail "The version bump needs a new changelog heading"
              pure True
      _ -> fail "Inconsistent base versions"

-- Stage all edits in a disposable checkout. A failed qlog or metadata check
-- leaves the caller's checkout untouched, including pending changelog entries.
prepare :: Release -> Version -> Bool -> IO ()
prepare r v dry = do
  let old = releaseVersion r
      proposed = r { packages = fmap (\p -> p {version = v}) (packages r) }
  ensureTag False proposed
  dirty <- git ["status","--porcelain","--untracked-files=normal"]
  unless (null dirty) $ fail "Commit or stash changes before preparing a release"
  hs <- mapMaybe heading . lines <$> readLog r
  if old == v && prettyShow v `elem` hs then do
    ensureReady r
    unless dry (putStrLn =<< notes r)
  else do
    when (old /= v) $ requireNext old v
    enabled <- hasQlog r
    unless enabled $ fail "Add changelog/config.yaml and a qlog entry before preparing a release"
    patch <- withSystemTempDirectory "clash-release" $ \tmp -> do
      let tree = tmp </> "source"
      bracket_ (callProcess "git" ["worktree","add","--quiet","--detach",tree,"HEAD"])
               (callProcess "git" ["worktree","remove","--force",tree]) $
        withCurrentDirectory tree $ do
          entries <- pending r
          when (null entries) $ fail "Add at least one qlog entry"
          qlog r ["check","--all"]
          when (old /= v) $ bumpFiles r v
          let placement = if null hs then "--append" else "--insert"
          qlog r ["collect","--version",prettyShow v,placement,"CHANGELOG.md","--delete"]
          -- qlog indents empty lines in multi-paragraph entries.
          raw <- readLog r
          unless (mapMaybe heading (lines raw) == prettyShow v : hs) $
            fail "Expected qlog to add one release heading. Use ### for version-like subsections."
          let trimBlank s | all isSpace s = ""
                          | otherwise = s
              (start, entry) = break ((== Just (prettyShow v)) . heading) (lines raw)
              (body, older) = break ((/= Nothing) . heading) (drop 1 entry)
          writeFile (changelog r) (unlines (start ++ take 1 entry ++ map trimBlank body ++ older))
          ensureReady proposed
          callProcess "git" ["diff","--check"]
          git ["diff","--binary","--no-ext-diff","--no-textconv"]
    if dry then putStr patch else do
      _ <- readProcess "git" ["apply","-"] patch
      putStrLn =<< notes proposed
