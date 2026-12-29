{-# LANGUAGE OverloadedStrings #-}
module Clash.Release.Config
  ( loadGroups, selectGroup, releaseVersion, releaseTag, logRoot, selection ) where

import Clash.Release.Manifest (readPackage, validateGroup)
import Clash.Release.Types
import Control.Monad (unless, when)
import Data.Aeson (FromJSON(..), withObject, (.:), (.:?), (.!=))
import qualified Data.Aeson.KeyMap as KM
import Data.List (nub)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.List.NonEmpty as NE
import qualified Data.Yaml as Y
import Distribution.Pretty (prettyShow)
import Distribution.Version (Version)
import System.FilePath (takeDirectory)

data Config = Config VersionPolicy (NonEmpty FilePath)

instance FromJSON Config where
  parseJSON = withObject "release.yaml" $ \o -> do
    unless (all (`elem` ["packages", "version-policy"]) (KM.keys o)) $
      fail "Expected only packages and version-policy in release.yaml"
    mode <- o .:? "version-policy" .!= ("lockstep" :: String)
    strategy <- case mode of
      "lockstep" -> pure Lockstep
      "independent" -> pure Independent
      _ -> fail "version-policy must be lockstep or independent"
    Config strategy <$> o .: "packages"

loadGroups :: IO [Release]
loadGroups = do
  Config strategy paths <- Y.decodeFileEither "release.yaml" >>=
    either (fail . ("release.yaml: " ++) . Y.prettyPrintParseException) pure
  ps <- traverse readPackage paths
  let names = map name (NE.toList ps)
      dirs = map takeDirectory (NE.toList paths)
  unless (nub names == names) $ fail "Duplicate package in release.yaml"
  when (strategy == Independent && nub dirs /= dirs) $
    fail "Independent packages need separate changelog directories"
  let groups = case strategy of
        Lockstep -> [Release Lockstep ps]
        Independent -> [Release Independent (p :| []) | p <- NE.toList ps]
  mapM_ validateGroup groups
  pure groups

selection :: Release -> String
selection r = case policy r of
  Lockstep -> ""
  Independent -> prettyShow (name (NE.head (packages r)))

selectGroup :: String -> [Release] -> IO Release
selectGroup key groups = case filter ((== key) . selection) groups of
  [r] -> pure r
  _ | null key -> fail "Choose one independent package with --package NAME"
    | otherwise -> fail ("Unknown independent package: " ++ key)

releaseVersion :: Release -> Version
releaseVersion = version . NE.head . packages

releaseTag :: Release -> String
releaseTag r = prefix ++ "v" ++ prettyShow (releaseVersion r)
 where
  prefix = case policy r of
    Independent -> selection r ++ "-"
    Lockstep -> ""

logRoot :: Release -> FilePath
logRoot r = case policy r of
  Independent -> takeDirectory (cabalFile (NE.head (packages r)))
  Lockstep -> "."
