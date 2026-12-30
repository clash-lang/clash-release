module Clash.Release.Bundle (sdists, bundle, verifyBundle) where

import Clash.Release.Plan (Artifact(..), fileName)
import Clash.Release.Types
import qualified Codec.Archive.Tar as Tar
import Codec.Archive.Tar.Check (checkEntrySecurity, checkEntryTarbomb)
import qualified Codec.Compression.GZip as GZip
import Control.Applicative ((<|>))
import Control.Exception (toException)
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.List (isPrefixOf, sort)
import Distribution.Package (PackageName)
import Distribution.Parsec (simpleParsec)
import Distribution.Pretty (prettyShow)
import System.Directory
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.FilePath
import System.IO.Temp (withSystemTempDirectory)
import System.Process

-- Use only the selected manifests. A project's normal cabal.project may
-- contain unreleased dependencies, benchmarks or private HDL tests.
sdists :: Release -> FilePath -> IO ()
sdists release out = withSnapshot release out (const (pure ()))

withSnapshot :: Release -> FilePath -> (FilePath -> IO a) -> IO a
withSnapshot release out use = withSystemTempDirectory "sdist" $ \work -> do
  createDirectory out
  dest <- makeAbsolute out
  -- Build from the index. Untracked files (including old bundles) must
  -- never enter a release through Cabal source globs.
  callProcess "git" ["checkout-index", "--all", "--prefix=" ++ work </> "source/"]
  let paths = ["./source" </> cabalFile p | p <- toList (packages release)]
  writeFile (work </> "cabal.project") (project paths)
  withCurrentDirectory work $
    callProcess "cabal" ["sdist", "all", "--output-dir=" ++ dest]
  checkFiles dest (map (fileName . Source) (toList (packages release)))
  use (work </> "source")

project :: [FilePath] -> String
project paths = "packages: " ++ unwords paths ++ "\nwrite-ghc-environment-files: always\n"

-- Allow e.g. CPP workarounds for Haddock, without pulling the checkout's
-- packages, solver overrides or source-repository-package stanzas back in.
haddockSettings :: Release -> IO String
haddockSettings release = do
  let path = "cabal.release.project"
      allowed line = case words line of
        [] -> True
        ["package", pkg] -> case simpleParsec pkg :: Maybe PackageName of
          Just n -> policy release == Independent || n `elem` fmap name (packages release)
          Nothing -> False
        "haddock-options:" : _ -> " " `isPrefixOf` line
        _ -> "--" `isPrefixOf` dropWhile (== ' ') line
  exists <- doesFileExist path
  settings <- if not exists then pure "" else do
    link <- pathIsSymbolicLink path
    when link $ fail ("Refusing a symlink at " ++ path)
    readFile path
  unless (all allowed (lines settings)) $
    fail (path ++ " only accepts package names and indented haddock-options")
  pure settings

unpack :: FilePath -> String -> FilePath -> IO ()
unpack work top archive = do
  let check e = (toException <$> checkEntrySecurity e)
            <|> (toException <$> checkEntryTarbomb top e)
            <|> case Tar.entryContent e of
                  Tar.NormalFile {} -> Nothing
                  Tar.Directory -> Nothing
                  _ -> Just (toException (userError ("Unexpected link or special file in " ++ archive)))
  Tar.unpackAndCheck check work . Tar.read . GZip.decompress =<< BL.readFile archive

bundle :: Release -> FilePath -> IO ()
bundle release out = withSystemTempDirectory "bundle" $ \work -> do
  expected <- manifest release
  settings <- withSnapshot release out $ \source ->
    withCurrentDirectory source (haddockSettings release)
  let selected = toList (packages release)
      interface p = work </> (packageId p ++ "-docs") </> (prettyShow (name p) ++ ".haddock")
      -- Cabal doesn't install local interfaces. Earlier libraries have already
      -- been documented and unpacked when we reach each dependent library.
      links p = case takeWhile (/= p) selected of
        [] -> ""
        earlier -> unlines $
          ("package " ++ prettyShow (name p)) :
          [ "  haddock-options: --read-interface=/package/" ++ packageId dep ++ "/docs," ++ interface dep
          | dep <- earlier ]
  writeFile (work </> "cabal.project") $
    project (map packageId selected) ++ settings ++ "\n" ++ concatMap links selected
  forM_ selected $ \p -> do
    let dir = work </> packageId p
    unpack work (packageId p) (out </> fileName (Source p))
    original <- BS.readFile (cabalFile p)
    archived <- BS.readFile (dir </> takeFileName (cabalFile p))
    unless (original == archived) $ fail ("Manifest differs in sdist for " ++ packageId p)
    withCurrentDirectory dir $ callProcess "cabal" ["check"]

  -- Extra and NatNormalise run GHC from their tests.
  ghc <- findExecutable "ghc" >>= maybe (fail "ghc not found") pure
  inherited <- getEnvironment
  let environment = ("HC", ghc) : filter ((/= "HC") . fst) inherited
      cabal args = do
        let cmd = (proc "cabal" args) { cwd = Just work, env = Just environment }
        result <- withCreateProcess cmd (\_ _ _ -> waitForProcess)
        unless (result == ExitSuccess) $ fail ("cabal " ++ unwords args ++ " failed")
  cabal ["build", "all", "--enable-tests"]
  cabal ["test", "all", "--test-show-details=direct"]
  forM_ selected $ \p -> do
    let lib = prettyShow (name p)
        top = packageId p ++ "-docs"
        file = fileName (Documentation p)
    cabal ["haddock", "lib:" ++ lib, "--haddock-for-hackage"]
    copyFile (work </> "dist-newstyle" </> file) (out </> file)
    unpack work top (out </> file)
    size <- getFileSize (interface p)
    when (size == 0) $ fail ("Empty Haddock interface for " ++ packageId p)

  actual <- manifest release
  unless (expected == actual) $ fail "Release checkout changed during the build"
  writeFile (out </> "MANIFEST") expected
  writeFile (out </> "SHA256SUMS") =<< checksums release out

manifest :: Release -> IO String
manifest release = do
  sha <- readProcess "git" ["rev-parse", "--verify", "HEAD"] ""
  -- Candidate preparation stages its patch on the base commit. Final
  -- publication additionally requires a clean index at the merge commit.
  dirty <- readProcess "git" ["diff", "--name-only", "--"] ""
  unless (null dirty) $ fail "Stage or discard unstaged changes before bundling"
  tree <- readProcess "git" ["write-tree"] ""
  pure (sha ++ tree ++ unlines (map packageId (toList (packages release))))

artifacts :: Release -> [FilePath]
artifacts release = "MANIFEST" :
  [fileName a | p <- toList (packages release), a <- [Source p, Documentation p]]

checksums :: Release -> FilePath -> IO String
checksums release out =
  readCreateProcess (proc "sha256sum" ("--" : artifacts release)) {cwd = Just out} ""

checkFiles :: FilePath -> [FilePath] -> IO ()
checkFiles dir expected = do
  files <- listDirectory dir
  unless (sort files == sort expected) $ fail ("Unexpected or missing artifacts in " ++ dir)
  forM_ files $ \file -> do
    link <- pathIsSymbolicLink (dir </> file)
    regular <- doesFileExist (dir </> file)
    unless (regular && not link) $ fail ("Expected a regular file: " ++ file)

-- Recompute hashes for exactly the expected names. Never take paths from
-- an uploaded checksum list or allow a partial list to validate.
verifyBundle :: Release -> FilePath -> IO ()
verifyBundle release out = do
  checkFiles out ("SHA256SUMS" : artifacts release)
  expected <- manifest release
  recorded <- readFile (out </> "MANIFEST")
  unless (expected == recorded) $ fail "Bundle is for a different commit, tree or package set"
  hashes <- checksums release out
  stored <- readFile (out </> "SHA256SUMS")
  unless (hashes == stored) $ fail "Release bundle checksum mismatch"
