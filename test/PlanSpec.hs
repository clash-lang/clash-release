module PlanSpec (tests) where

import Clash.Release.Hackage (sameCandidateDocs)
import Clash.Release.Plan
import Clash.Release.Types
import Control.Monad (unless)
import qualified Data.ByteString.Lazy.Char8 as BL
import Data.Either (isLeft)
import qualified Data.Map.Strict as Map
import Distribution.Package (mkPackageName)
import Distribution.Version (mkVersion)

tests :: IO ()
tests = do
  -- Compiler 1.10.3: four sources and three sets of Haddocks had landed.
  let pkg n = Package (mkPackageName n) (mkVersion [1,10,3]) (n ++ ".cabal")
      group = map pkg ["clash-prelude", "clash-prelude-hedgehog", "clash-lib"]
      hedgehog = pkg "clash-lib-hedgehog"
      ghc = pkg "clash-ghc"
      done = Remote Matches Matches Nothing
      ready = Remote Missing Missing (Just (Matches, Matches))
      partial lastState =
        [(p, done) | p <- group] ++ [(hedgehog, done { documentation = Missing }), (ghc, lastState)]
      resume = uploadPlan Published . partial
  unless (resume ready == Right [Documentation hedgehog, Source ghc, Documentation ghc]) $
    fail "Expected only the missing 1.10.3 artifacts"
  unless (uploadPlan Published [(p, done) | p <- group ++ [hedgehog, ghc]] == Right []) $
    fail "Completed publication must be a no-op"
  let blocked = [ready { candidateFiles = Just pair }
                | s <- [Missing, Differs], pair <- [(s, Matches), (Matches, s)]]
             ++ [done { source = Differs }, done { documentation = Differs }]
  unless (all (isLeft . resume) blocked) $
    fail "A conflict in the final package must stop the entire release"
  let lost = ready { candidateFiles = Just (Missing, Missing) }
  unless (isLeft (resume lost) &&
          uploadPlan Candidate (partial lost) == Right [Source ghc, Documentation ghc] &&
          isLeft (uploadPlan Candidate [(ghc, lost), (hedgehog, done { source = Differs })])) $
    fail "Restore only unpublished candidates after validating every published package"
  let path f = [packageId ghc ++ "-docs", f]
      interface = path "clash-ghc.haddock"
      docs = Map.fromList [(interface, BL.pack "/tmp/ghc1"), (path "index.html", BL.pack "docs")]
      reviewed = sameCandidateDocs ghc docs
  unless (reviewed (Map.insert interface (BL.pack "/tmp/ghc2") docs) &&
          not (any reviewed [Map.delete interface docs, Map.insert interface BL.empty docs,
                             Map.insert (path "index.html") (BL.pack "changed") docs])) $
    fail "Candidate docs must match except for a nonempty binary interface"
