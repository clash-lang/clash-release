{-# LANGUAGE OverloadedStrings #-}

module Clash.Release.Manifest (readPackage, validateGroup, checkLinks, bumpFiles) where

import Clash.Release.Types
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString.Char8 as B
import Data.Char (isAlphaNum, isAscii, isSpace)
import Data.List (nub)
import qualified Data.List.NonEmpty as NE
import Distribution.Fields (Field(..), FieldLine(..), Name(..), readFields)
import qualified Distribution.PackageDescription as C
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.Parsec (simpleParsec)
import Distribution.Parsec.Position (positionRow)
import Distribution.Pretty (prettyShow)
import Distribution.Version (Version, isSpecificVersion, versionNumbers, withinRange)
import System.Directory (doesFileExist, pathIsSymbolicLink)
import System.FilePath ((</>), splitDirectories, takeBaseName, takeExtension)

checkPath :: FilePath -> IO ()
checkPath path = do
  let parts = splitDirectories path
      safe (x:xs) = isAlphaNum x && all (\c -> isAlphaNum c || c `elem` ("_-." :: String)) xs
      safe [] = False
  unless (not (null parts) && all isAscii path && all safe parts) $
    fail ("Expected a plain repository-relative path: " ++ path)
  forM_ (scanl1 (</>) parts) $ \p -> do
    link <- pathIsSymbolicLink p
    when link $ fail ("Refusing to follow symlink: " ++ p)

description :: FilePath -> IO C.PackageDescription
description path = do
  checkPath path
  bytes <- B.readFile path
  case parseGenericPackageDescriptionMaybe bytes of
    Nothing -> fail ("Invalid Cabal manifest: " ++ path)
    Just pkg -> pure (flattenPackageDescription pkg)

readPackage :: FilePath -> IO Package
readPackage path = do
  pkg <- C.package <$> description path
  unless (takeExtension path == ".cabal" && takeBaseName path == prettyShow (C.pkgName pkg)) $
    fail ("Manifest path does not match package " ++ prettyShow (C.pkgName pkg) ++ ": " ++ path)
  unless (length (versionNumbers (C.pkgVersion pkg)) == 3) $
    fail ("Expected an A.B.C package version in " ++ path)
  pure (Package (C.pkgName pkg) (C.pkgVersion pkg) path)

validateGroup :: Release -> IO ()
validateGroup release = do
  let ps = NE.toList (packages release)
      names = map name ps
  unless (names == nub names) $ fail "Duplicate package in release"
  case policy release of
    Lockstep -> unless (all ((== version (NE.head (packages release))) . version) ps) $
      fail "Lockstep packages must have the same version"
    Independent -> unless (length ps == 1) $ fail "Select one independent package"
  forM_ ps $ \p -> do
    pkg <- description (cabalFile p)
    -- Test suites and benchmarks run against the whole local project.
    -- Only dependencies needed to install a package constrain publication.
    let shipped = pkg {C.testSuites = [], C.benchmarks = []}
        setup = maybe [] C.setupDepends (C.setupBuildInfo pkg)
        deps = [(C.depPkgName d, C.depVerRange d) | d <- C.allBuildDepends shipped ++ setup]
        tools = [(n, v) | bi <- C.allBuildInfo shipped, C.ExeDependency n _ v <- C.buildToolDepends bi]
    forM_ (deps ++ tools) $ \(n, bounds) -> do
      when (n /= name p && n `elem` names) $ do
        unless (n `elem` takeWhile (/= name p) names) $
          fail ("Release " ++ prettyShow n ++ " before " ++ prettyShow (name p))
        unless (version p `withinRange` bounds) $
          fail (cabalFile p ++ " has an incompatible dependency: " ++ prettyShow n ++ " " ++ prettyShow bounds)

replace :: B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString
replace old new input = case B.breakSubstring old input of
  (_, "") -> input
  (prefix, rest) -> prefix <> new <> B.drop (B.length old) rest

checkLinks :: Release -> IO ()
checkLinks release = linkedVersions release Nothing

-- Only preparation writes these references. Recovery verifies them in place.
linkedVersions :: Release -> Maybe Version -> IO ()
linkedVersions release next = forM_ (packages release) $ \p -> do
  let link path prefix suffix = do
        checkPath path
        input <- B.readFile path
        let ref v = prefix <> B.pack (prettyShow v) <> suffix
            expected = ref (version p)
        unless (expected `B.isInfixOf` input) $ fail ("Stale version reference in " ++ path)
        forM_ next $ \v -> B.writeFile path (replace expected (ref v) input)
  case prettyShow (name p) of
    "clash-protocols" -> link (cabalFile p) "clash-lang/clash-protocols/blob/v" "/README.md"
    "clash-ghc" -> do
      exists <- doesFileExist "docs/conf.py"
      when exists $ link "docs/conf.py" "version = '" "'"
    _ -> pure ()

-- Commas inside braces separate libraries or versions of one dependency.
splitDependencies :: B.ByteString -> [B.ByteString]
splitDependencies = go False 0
 where
  go inside i s
    | i == B.length s = [s]
    | otherwise = case B.index s i of
        ',' | not inside -> B.take i s : splitDependencies (B.drop (i+1) s)
        '{' -> go True (i+1) s
        '}' -> go False (i+1) s
        _ -> go inside (i+1) s

-- Use Cabal's field locations to avoid reformatting the file or changing
-- similarly named dependencies in prose, comments and examples.
bumpFiles :: Release -> Version -> IO ()
bumpFiles release next = do
  validateGroup release
  forM_ ps $ \p -> do
    let path = cabalFile p
    bytes <- B.readFile path
    fields <- either (fail . show) pure (readFields bytes)
    let edits = concatMap changes fields
        edit i = maybe id id (lookup i edits)
        updated = B.intercalate "\n" (zipWith edit [1..] (B.split '\n' bytes))
    B.writeFile path updated
  linkedVersions release (Just next)
  fresh <- traverse (readPackage . cabalFile) ps
  unless (all ((== next) . version) fresh) $ fail "Could not update every package version"
  validateGroup release {packages = fresh}
 where
  ps = packages release
  current = version (NE.head ps)
  old = B.pack (prettyShow current)
  new = B.pack (prettyShow next)
  changes (Section _ _ fields) = concatMap changes fields
  changes (Field (Name _ label) rows)
    | label `elem` ["version", "build-depends", "setup-depends", "build-tool-depends"] =
        -- Parse logical fields, then map edits back to the original physical lines.
        let field = B.intercalate "\n" [value | FieldLine _ value <- rows]
            edit (FieldLine pos value) updated = (positionRow pos, replace value updated)
        in zipWith edit rows (B.split '\n' (update label field))
    | otherwise = []
  update "version" = replace old new
  update label = B.intercalate "," . map (pin label) . splitDependencies
  pin label input
    | Just (n, bounds) <- dependency label (B.unpack (B.dropWhile isSpace input))
    , n `elem` fmap name ps
    , isSpecificVersion bounds == Just current = replace old new input
    | otherwise = input
  dependency "build-tool-depends" value = do
    C.ExeDependency n _ bounds <- simpleParsec value
    pure (n, bounds)
  dependency _ value = do
    d <- simpleParsec value
    pure (C.depPkgName d, C.depVerRange d)
