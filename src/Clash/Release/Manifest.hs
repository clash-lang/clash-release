{-# LANGUAGE OverloadedStrings #-}

module Clash.Release.Manifest (readPackage, validateGroup, bumpFiles, checkMatrix) where

import Clash.Release.Types
import Control.Monad (forM_, unless, when)
import qualified Data.ByteString.Char8 as B
import Data.Char (isAlphaNum, isAscii, isSpace)
import Data.List (isPrefixOf, nub, sort)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (maybeToList)
import Distribution.Compiler (CompilerFlavor(GHC))
import Distribution.Fields (Field(..), FieldLine(..), Name(..), readFields)
import qualified Distribution.PackageDescription as C
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.Parsec (simpleParsec)
import Distribution.Parsec.Position (positionRow)
import Distribution.Pretty (prettyShow)
import Distribution.Version (Version, isSpecificVersion, withinRange)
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
  pure (Package (C.pkgName pkg) (C.pkgVersion pkg) path)

-- Keep the existing haskell-ci compiler jobs in the plugin repositories.
checkMatrix :: Release -> IO ()
checkMatrix r = do
  let path = ".github/workflows/haskell-ci.yml"
      p = NE.head (packages r)
  exists <- doesFileExist path
  when (exists && "ghc-typelits-" `isPrefixOf` prettyShow (name p)) $ do
    pkg <- description (cabalFile p)
    workflow <- readFile path
    let specified = ["ghc-" ++ prettyShow v | (GHC, bounds) <- C.testedWith pkg,
                    Just v <- [isSpecificVersion bounds]]
        matrix = [v | ["-", "compiler:", v] <- map words (lines workflow)]
    unless (not (null specified) && sort specified == sort matrix) $
      fail "GHC matrix differs from tested-with. Regenerate haskell-ci.yml."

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
    let libs = maybeToList (C.library pkg) ++ C.subLibraries pkg
    forM_ (concatMap (C.targetBuildDepends . C.libBuildInfo) libs) $ \dep -> do
      let n = C.depPkgName dep
      when (n /= name p && n `elem` names) $ do
        unless (n `elem` takeWhile (/= name p) names) $
          fail ("Release " ++ prettyShow n ++ " before " ++ prettyShow (name p))
        unless (version p `withinRange` C.depVerRange dep) $
          fail (cabalFile p ++ " has an incompatible dependency: " ++ prettyShow dep)

replace :: B.ByteString -> B.ByteString -> B.ByteString -> B.ByteString
replace old new input = case B.breakSubstring old input of
  (_, "") -> input
  (prefix, rest) -> prefix <> new <> B.drop (B.length old) rest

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
    result <- if prettyShow (name p) == "clash-protocols"
      then linkedVersion path "clash-lang/clash-protocols/blob/v" "/README.md" updated
      else pure updated
    B.writeFile path result
  let docs = "docs/conf.py"
  hasDocs <- doesFileExist docs
  when (hasDocs && any ((== "clash-ghc") . prettyShow . name) ps) $ do
    checkPath docs
    B.readFile docs >>= linkedVersion docs "version = '" "'" >>= B.writeFile docs
  fresh <- traverse (readPackage . cabalFile) ps
  unless (all ((== next) . version) fresh) $ fail "Could not update every package version"
  validateGroup release {packages = fresh}
 where
  ps = packages release
  current = version (NE.head ps)
  old = B.pack (prettyShow current)
  new = B.pack (prettyShow next)
  changes (Section _ _ fields) = concatMap changes fields
  changes (Field (Name _ label) rows) =
    [ (positionRow pos, replace value (update label value))
    | FieldLine pos value <- rows, label == "version" || label == "build-depends" ]
  update "version" = replace old new
  update _ = B.intercalate "," . map pin . B.split ','
  pin input
    | Just dep <- simpleParsec (B.unpack (B.dropWhile isSpace input))
    , C.depPkgName dep `elem` fmap name ps
    , isSpecificVersion (C.depVerRange dep) == Just current = replace old new input
    | otherwise = input
  linkedVersion path prefix suffix input = do
    let expected = prefix <> old <> suffix
    unless (expected `B.isInfixOf` input) $ fail ("Stale version reference in " ++ path)
    pure (replace expected (prefix <> new <> suffix) input)
