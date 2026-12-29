module Main (main) where

import Clash.Release.Config
import Clash.Release.Manifest (bumpFiles)
import Clash.Release.Prepare
import Clash.Release.Types
import Control.Exception (IOException, catch)
import Control.Monad (unless)
import Data.List (isInfixOf)
import Distribution.Version (mkVersion)
import qualified PlanSpec
import System.Directory
import System.FilePath ((</>))
import System.IO (readFile')
import System.IO.Temp (withSystemTempDirectory)

assert :: Bool -> String -> IO ()
assert ok msg = unless ok (fail msg)

reject :: IO a -> IO ()
reject action = do
  failed <- (action >> pure False) `catch` \(_ :: IOException) -> pure True
  assert failed "Expected failure"

fixture :: String -> String -> String -> IO ()
fixture pkg v deps = do
  createDirectoryIfMissing True pkg
  writeFile (pkg </> pkg ++ ".cabal") $ unlines
    [ "cabal-version: 3.0", "name: " ++ pkg, "-- keep 0.1.0 here"
    , "Version:    " ++ v
    , "library", "  build-depends: base" ++ deps
    , "  default-language: Haskell2010" ]
  writeFile (pkg </> "CHANGELOG.md") ("## " ++ v ++ "\n\nReleased " ++ pkg ++ "\n")

main :: IO ()
main = do
  PlanSpec.tests
  let v = mkVersion [0,1,0]
      next = mkVersion [0,1,1]
  assert (nextVersions v == [next, mkVersion [0,2,0]]) "PVP bump"
  assert (all (either (const True) (const False) . parseVersion) ["", "v1.0", "1.01.0", "2..1", "1.0", "1.0.2.0"]) "Invalid version"
  withSystemTempDirectory "clash-release-test" $ \tmp -> withCurrentDirectory tmp $ do
    fixture "parser" "0.1.0" ""
    fixture "compiler" "0.1.0" ", parser == 0.1.0"
    let config = writeFile "release.yaml"
        ordered = "packages: [parser/parser.cabal, compiler/compiler.cabal]\n"
    config "packages: [compiler/compiler.cabal, parser/parser.cabal]"
    reject loadGroups
    -- Dependencies of shipped executables and setup scripts also constrain order.
    let compiler = "compiler/compiler.cabal"
        setup = "build-type: Custom\ncustom-setup\n  setup-depends: Cabal, parser == 0.1.0\n"
        exe = "executable cli\n  main-is: Main.hs\n  build-depends: base, parser\n    == 0.1.0\n"
    fixture "compiler" "0.1.0" ""
    appendFile compiler exe
    reject loadGroups
    fixture "compiler" "0.1.0" ""
    raw <- readFile' compiler
    let (header, component) = break (== "library") (lines raw)
    writeFile compiler (unlines header ++ setup ++ unlines component)
    reject loadGroups
    -- One dependency can select multiple libraries.
    writeFile compiler (unlines header ++ setup ++
      "library\n  build-depends: base, parser:{parser,lexer} == 0.1.0, text\n" ++ exe)
    config "packages: [parser/parser.cabal, parser/parser.cabal]"
    reject loadGroups
    config ("version-policy: typo\n" ++ ordered)
    reject loadGroups
    config ordered
    group <- loadGroups >>= selectGroup ""
    assert (policy group == Lockstep && releaseTag group == "v0.1.0") "Lockstep default"
    writeFile "CHANGELOG.md" "# Changelog\n\n## 0.1.0\n\nFirst release\n\n## 0.0.1\nOlder notes\n"
    body <- notes group
    assert (body == "First release") "Keep only the selected notes"
    appendFile "CHANGELOG.md" "## 0.1.0\nDuplicate\n"
    reject (notes group)
    writeFile "CHANGELOG.md" "## 0.0.1\nOld notes\n## 0.1.0\nWrong order\n"
    reject (notes group)
    bumpFiles group next
    updated <- readFile' "compiler/compiler.cabal"
    assert ("parser:{parser,lexer} == 0.1.1, text" `isInfixOf` updated) "Multiple sublibraries"
    assert (all (`isInfixOf` updated) ["-- keep 0.1.0 here", "Version:    0.1.1", "parser == 0.1.1", "parser\n    == 0.1.1"]) "Minimal edits"
    fixture "compiler" "2.3.4" ", parser"
    reject loadGroups
    config ("version-policy: independent\n" ++ ordered)
    groups <- loadGroups
    reject (selectGroup "" groups)
    reject (selectGroup "unknown" groups)
    one <- selectGroup "compiler" groups
    assert (releaseTag one == "compiler-v2.3.4") "Independent tag"
    assert (logRoot one == "compiler") "Independent changelog"
    bumpFiles one (mkVersion [2,3,5])
    other <- loadGroups >>= selectGroup "parser"
    assert (releaseVersion other == next) "Independent bump changed a sibling"
    fixture "clash-ghc" "0.1.1" ""
    config "packages: [clash-ghc/clash-ghc.cabal]"
    writeFile "CHANGELOG.md" "## 0.1.1\n\nReady to release\n"
    createDirectory "docs"
    writeFile "docs/conf.py" "version = '0.1.0'\n"
    compilerRelease <- loadGroups >>= selectGroup ""
    reject (ensureReady compilerRelease)
    writeFile "docs/conf.py" "version = '0.1.1'\n"
    ensureReady compilerRelease
  putStrLn "Release planning, Cabal metadata and changelogs passed"
