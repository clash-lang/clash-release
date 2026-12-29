module PlanSpec (tests) where

import Clash.Release.Plan
import Clash.Release.Types
import Control.Monad (unless)
import Data.Either (isLeft)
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
      resume lastState = publicationPlan $
        [(p, done) | p <- group] ++ [(hedgehog, done { documentation = Missing }), (ghc, lastState)]
  unless (resume ready == Right [Documentation hedgehog, Source ghc, Documentation ghc]) $
    fail "Expected only the missing 1.10.3 artifacts"
  unless (publicationPlan [(p, done) | p <- group ++ [hedgehog, ghc]] == Right []) $
    fail "Completed publication must be a no-op"
  let blocked = [ready { candidateFiles = Just pair }
                | s <- [Missing, Differs], pair <- [(s, Matches), (Matches, s)]]
             ++ [done { source = Differs }, done { documentation = Differs }]
  unless (all (isLeft . resume) blocked) $
    fail "A conflict in the final package must stop the entire release"
