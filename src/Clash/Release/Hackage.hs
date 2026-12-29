module Clash.Release.Hackage
  ( preflight, verifyCandidate, candidate, status, publish, sameCandidateDocs
  ) where

import Clash.Release.Plan
import Clash.Release.Types
import qualified Codec.Archive.Tar as Tar
import qualified Codec.Archive.Tar.Entry as Tar
import qualified Codec.Compression.GZip as GZip
import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_, unless, when)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.Foldable (toList)
import Data.List (inits)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Distribution.Pretty (prettyShow)
import System.Exit (ExitCode(..))
import System.FilePath.Posix ((</>), isAbsolute, splitDirectories)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

data Target = Candidate | Published deriving Eq
data Comparison = ReviewCandidate | VerifyUpload Target

remote :: Target -> Artifact -> String
remote target artifact = packageId p ++ prefix ++ suffix
 where
  prefix = if target == Candidate then "/candidate/" else "/"
  (p, suffix) = case artifact of
    Source pkg -> (pkg, fileName artifact)
    Documentation pkg -> (pkg, "docs.tar")

-- A network failure, unexpected HTTP status or unreadable file must never
-- look like permission to upload a missing archive.
fetch :: Target -> Artifact -> IO (Maybe BS.ByteString)
fetch target artifact = withSystemTempDirectory "hackage" $ \tmp -> do
  let out = tmp </> "archive"
      url = "https://hackage.haskell.org/package/" ++ remote target artifact
  (exit, code, _) <- readProcessWithExitCode "curl"
    [ "-q", "-sSL", "--proto", "=https", "--retry", "2", "--max-time", "60"
    , "-H", "Cache-Control: no-cache", "-o", out, "-w", "%{http_code}", url ] ""
  case (exit, code) of
    (ExitSuccess, "404") -> pure Nothing
    (ExitSuccess, "200") -> Just <$> BS.readFile out
    _ -> fail ("Cannot check " ++ url ++ " (" ++ show exit ++ ", HTTP " ++ code ++ ")")

-- Hackage serves a plain tar. Cabal's tar.gz may differ in timestamps,
-- compression and member order. Compare only regular files in memory.
type DocFiles = Map.Map [String] BL.ByteString

docFiles :: BS.ByteString -> IO DocFiles
docFiles bytes = go Set.empty Map.empty (Tar.decodeLongNames (Tar.read plain))
 where
  plain | BS.pack [0x1f, 0x8b] `BS.isPrefixOf` bytes = GZip.decompress (BL.fromStrict bytes)
        | otherwise = BL.fromStrict bytes
  go _ files Tar.Done
    | Map.null files = fail "Empty documentation archive"
    | otherwise = pure files
  go _ _ (Tar.Fail err) = fail ("Invalid documentation archive: " ++ show err)
  go dirs files (Tar.Next entry rest) = do
    let path = Tar.entryTarPath entry
        parts = filter (/= ".") (splitDirectories path)
        parents = init (inits parts)
        invalid = "Unsafe or duplicate documentation entry: " ++ show path
    when (isAbsolute path || '\\' `elem` path || ".." `elem` parts ||
          any (`Map.member` files) (parts : parents)) (fail invalid)
    let dirs' = foldr Set.insert dirs parents
    case Tar.entryContent entry of
      Tar.Directory -> go (Set.insert parts dirs') files rest
      Tar.NormalFile body n
        | not (null parts), Set.notMember parts dirs', n == BL.length body ->
            go dirs' (Map.insert parts body files) rest
      _ -> fail invalid

-- The two builds can embed different temporary CPP paths in the interface.
-- Only the reviewed web files must reproduce exactly across builds.
sameCandidateDocs :: Package -> DocFiles -> DocFiles -> Bool
sameCandidateDocs p a b =
  hasInterface a && hasInterface b && Map.delete key a == Map.delete key b
 where
  key = [packageId p ++ "-docs", prettyShow (name p) ++ ".haddock"]
  hasInterface = maybe False (not . BL.null) . Map.lookup key

compareRemote :: FilePath -> Comparison -> Artifact -> IO Match
compareRemote dir comparison artifact = do
  let (target, sameDocs) = case comparison of
        ReviewCandidate -> (Candidate, sameCandidateDocs)
        VerifyUpload t -> (t, const (==))
  expected <- BS.readFile (dir </> fileName artifact)
  same <- case artifact of
    Source _ -> pure (pure . (expected ==))
    Documentation p -> do
      files <- docFiles expected
      pure (fmap (sameDocs p files) . docFiles)
  fetched <- fetch target artifact
  case fetched of
    Nothing -> pure Missing
    Just found -> do
      equal <- same found
      pure (if equal then Matches else Differs)

preflight :: Release -> IO ()
preflight release = forM_ (packages release) $ \p -> do
  found <- fetch Published (Source p)
  case found of
    Just _ -> fail (packageId p ++ " is already published")
    Nothing -> pure ()

requireCandidate :: FilePath -> Artifact -> IO ()
requireCandidate dir artifact = do
  result <- compareRemote dir ReviewCandidate artifact
  unless (result == Matches) $
    fail ("Candidate " ++ fileName artifact ++ ": " ++ show result)

verifyCandidate :: Release -> FilePath -> IO ()
verifyCandidate release dir = forM_ (packages release) (requireCandidate dir . Source)

inspect :: Release -> FilePath -> IO [Artifact]
inspect release dir = do
  states <- forM (toList (packages release)) $ \p -> do
    let compareBoth target = (,) <$> compareRemote dir target (Source p)
                                 <*> compareRemote dir target (Documentation p)
        summary (s,d) = "source: " ++ show s ++ ", docs: " ++ show d
    (src, docs) <- compareBoth (VerifyUpload Published)
    reviewed <- if src == Missing then Just <$> compareBoth ReviewCandidate else pure Nothing
    putStrLn $ packageId p ++ "  " ++ summary (src, docs)
      ++ maybe "" (("  candidate " ++) . summary) reviewed
    pure (p, Remote src docs reviewed)
  either fail pure (publicationPlan states)

status :: Release -> FilePath -> IO ()
status release dir = do
  remaining <- inspect release dir
  putStrLn (show (length remaining) ++ " uploads remaining")
  mapM_ (putStrLn . fileName) remaining

candidate :: String -> Release -> FilePath -> IO ()
candidate token release dir = do
  preflight release
  forM_ (packages release) $ \p -> do
    _ <- docFiles =<< BS.readFile (dir </> fileName (Documentation p))
    pure ()
  forM_ (packages release) $ \p -> do
    -- Refresh both files on every run, even for an existing candidate.
    mapM_ (upload token dir Candidate) [Source p, Documentation p]
    putStrLn ("https://hackage.haskell.org/package/" ++ packageId p ++ "/candidate")

publish :: String -> Release -> FilePath -> IO ()
publish token release dir = do
  remaining <- inspect release dir
  mapM_ (upload token dir Published) remaining

upload :: String -> FilePath -> Target -> Artifact -> IO ()
upload token dir target artifact = case (target, artifact) of
  -- Published docs can appear between planning and uploading the source.
  (Published, Documentation _) -> reconcile delays
  _ -> attempt delays
 where
  delays = [5, 15, 0]
  args = ["upload", "--token=" ++ token] ++ ["--publish" | target == Published] ++
    ["--documentation" | Documentation _ <- [artifact]] ++ [dir </> fileName artifact]
  reconcile rest = do
    observed <- compareRemote dir (VerifyUpload target) artifact
    case observed of
      Matches -> pure ()
      Differs | target == Published -> fail ("Published content differs for " ++ fileName artifact)
      _ -> attempt rest
  attempt [] = fail ("Upload failed for " ++ fileName artifact ++ ". Re-run to resume.")
  attempt (delay : rest) = do
    case (target, artifact) of
      (Published, Source p) -> mapM_ (requireCandidate dir) [Source p, Documentation p]
      _ -> pure ()
    putStrLn ("Uploading " ++ fileName artifact ++ " (attempt " ++ show (3 - length rest) ++ "/3)")
    -- A local Cabal repository can have Hackage's name but a different URL.
    -- Use the same destination as fetch and keep token-bearing errors private.
    result <- withSystemTempDirectory "hackage" $ \tmp -> do
      let config = tmp </> "config"
      writeFile config "repository hackage.haskell.org\n  url: https://hackage.haskell.org/\n"
      timeout 90000000 $ try @IOException $
        readProcessWithExitCode "cabal" (("--config-file=" ++ config) : args) ""
    case result of
      Just (Right (ExitSuccess, _, _)) -> pure ()
      _ -> do
        -- A timeout can mean the server accepted the upload but the reply
        -- was lost. Reconcile before resending, including on the last try.
        threadDelay (delay * 1000000)
        reconcile rest
