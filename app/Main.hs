module Main (main) where

import Clash.Release.Bundle
import Clash.Release.Config
import qualified Clash.Release.Hackage as Hackage
import Clash.Release.Prepare
import Clash.Release.Types
import Control.Exception (IOException, catch)
import Control.Monad (forM_, unless)
import qualified Data.List.NonEmpty as NE
import Data.Maybe (fromMaybe)
import Distribution.Pretty (prettyShow)
import Distribution.Version (Version)
import Options.Applicative
import System.Environment (lookupEnv, unsetEnv)
import System.Exit (die)
import System.FilePath ((</>))
import System.IO.Error (ioeGetErrorString, isUserError)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcess)

data Command
  = Check | Detect String | Recover Version
  | Prepare Version Bool | Preflight | Bundle FilePath
  | Candidate FilePath | VerifyCandidate | Status FilePath | Publish FilePath
  | Info | Notes | Links

cli :: Parser (Maybe String, Command)
cli = (,) <$> optional (strOption (long "package" <> metavar "NAME" <> help "Select an independent package"))
          <*> hsubparser
  ( cmd "check" "Validate manifests, ordering and changelogs" checks
 <> cmd "prepare" "Prepare a version bump or recover the current version"
      (Prepare <$> argument versionReader (metavar "VERSION")
               <*> switch (long "dry-run" <> help "Print a patch without modifying the checkout"))
 <> cmd "preflight" "Check that the tag and all published packages are absent" (pure Preflight)
 <> cmd "bundle" "Build and test the unpacked sources and generate Haddocks" (Bundle <$> directory)
 <> cmd "candidate" "Replace the public Hackage candidates and documentation" (Candidate <$> directory)
 <> cmd "verify-candidate" "Compare source distributions with Hackage candidates" (pure VerifyCandidate)
 <> cmd "status" "Show published files and remaining uploads" (Status <$> directory)
 <> cmd "publish" "Publish the reviewed bundle, resuming after interrupted uploads" (Publish <$> directory)
 <> cmd "info" "Print release metadata as key=value lines" (pure Info)
 <> cmd "links" "Print candidate links as Markdown" (pure Links)
 <> cmd "notes" "Print the release notes" (pure Notes)
  )
 where
  cmd key desc p = command key (info (p <**> helper) (progDesc desc))
  directory = strArgument (metavar "DIR" <> value "bundle" <> help "Bundle directory (default: bundle)")
  versionReader = eitherReader parseVersion
  checks = Detect <$> strOption (long "base" <> metavar "REF" <> help "Emit metadata only for a release since REF")
       <|> Recover <$> option versionReader (long "recover" <> metavar "VERSION" <> help "Verify the current unpublished version")
       <|> pure Check

packageUrl :: Package -> String
packageUrl p = "https://hackage.haskell.org/package/" ++ packageId p

metadata :: Release -> IO ()
metadata r = putStr $ unlines
  [ "tag=" ++ releaseTag r
  , "version=" ++ prettyShow (releaseVersion r)
  , "package=" ++ selection r
  , "url=" ++ packageUrl (NE.last (packages r)) ]

run :: String -> Maybe String -> Command -> IO ()
run key credential cmd = do
  groups <- loadGroups
  let chosen = selectGroup key groups
      token = case credential of
        Just t | not (null t) -> pure t
        _ -> fail "Set HACKAGE_TOKEN to upload to Hackage"
  case cmd of
    Check -> do
      targets <- if null key then pure groups else (:[]) <$> chosen
      forM_ targets $ \r -> check r >> mapM_ (putStrLn . packageId) (packages r)
    Detect base -> do
      mapM_ check groups
      found <- detect base groups
      forM_ found $ \r -> do
        unless (null key || selection r == key) $ fail "Unexpected package release"
        metadata r
    Recover v -> do
      mapM_ check groups
      r <- chosen
      unless (v == releaseVersion r) $ fail "Expected the current unpublished version"
      ensureReady r
      ensureTag False r
      metadata r
    Prepare v dry -> chosen >>= \r -> prepare r v dry
    Info -> chosen >>= metadata
    Notes -> chosen >>= notes >>= putStrLn
    Links -> do
      r <- chosen
      forM_ (packages r) $ \p ->
        putStrLn ("- [" ++ packageId p ++ " candidate and Haddocks](" ++ packageUrl p ++ "/candidate)")
    Preflight -> do
      mapM_ check groups
      r <- chosen
      ensureReady r
      ensureTag False r
      Hackage.preflight r
    Bundle dir -> chosen >>= \r -> bundle r dir
    VerifyCandidate -> do
      r <- chosen
      ensureReady r
      withSystemTempDirectory "verify-candidate" $ \temp -> do
        let dir = temp </> "sources"
        sdists r dir
        Hackage.verifyCandidate r dir
    Status dir -> do
      r <- chosen
      verifyBundle r dir
      Hackage.status r dir
    Candidate dir -> do
      r <- chosen
      ensureReady r
      ensureTag False r
      verifyBundle r dir
      token >>= \t -> Hackage.candidate t r dir
    Publish dir -> do
      r <- chosen
      clean <- readProcess "git" ["status","--porcelain","--untracked-files=no"] ""
      unless (null clean) $ fail "Publish only from a clean, committed release"
      ensureReady r
      ensureTag True r
      verifyBundle r dir
      token >>= \t -> Hackage.publish t r dir

main :: IO ()
main = do
  (selected, cmd) <- customExecParser (prefs showHelpOnEmpty)
    (info (cli <**> helper) (fullDesc <> progDesc "Prepare and publish Clash packages"))
  fallback <- fromMaybe "" <$> lookupEnv "CLASH_RELEASE_PACKAGE"
  -- Never pass the upload credential to qlog, git, or build subprocesses.
  credential <- lookupEnv "HACKAGE_TOKEN"
  unsetEnv "HACKAGE_TOKEN"
  run (fromMaybe fallback selected) credential cmd `catch` \(e :: IOException) ->
    die ("clash-release: " ++ if isUserError e then ioeGetErrorString e else show e)
