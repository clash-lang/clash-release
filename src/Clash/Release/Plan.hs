module Clash.Release.Plan
  ( Artifact(..), Match(..), Remote(..), fileName, publicationPlan
  ) where

import Clash.Release.Types (Package, packageId)

data Artifact = Source Package | Documentation Package
  deriving (Eq, Show)

fileName :: Artifact -> FilePath
fileName (Source p) = packageId p ++ ".tar.gz"
fileName (Documentation p) = packageId p ++ "-docs.tar.gz"

data Match = Missing | Matches | Differs
  deriving (Eq, Show)

-- Hackage removes the candidate when the source is published. A retry may
-- therefore need only the documentation, with no candidate available.
data Remote = Remote
  { source :: Match
  , documentation :: Match
  , candidateFiles :: Maybe (Match, Match) -- source and Haddocks
  } deriving (Eq, Show)

-- Check the whole group before the first irreversible upload. Keep the
-- configured package order, with each source before its documentation.
publicationPlan :: [(Package, Remote)] -> Either String [Artifact]
publicationPlan = fmap concat . traverse plan
 where
  plan (p, state)
    | source state == Differs = conflict (Source p)
    | documentation state == Differs = conflict (Documentation p)
    | source state == Missing && candidateFiles state /= Just (Matches, Matches) =
        Left ("Missing or different candidate source or documentation for " ++ packageId p)
    | otherwise = Right $
        [Source p | source state == Missing] ++
        [Documentation p | documentation state == Missing]
  conflict a = Left ("Published content differs for " ++ fileName a)
