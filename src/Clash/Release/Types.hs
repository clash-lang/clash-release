module Clash.Release.Types where

import Data.List.NonEmpty (NonEmpty)
import Distribution.Package (PackageName)
import Distribution.Pretty (prettyShow)
import Distribution.Version (Version)

data VersionPolicy = Lockstep | Independent
  deriving (Eq, Show)

data Package = Package
  { name :: PackageName
  , version :: Version
  , cabalFile :: FilePath
  } deriving (Eq, Show)

-- A release is either the complete lockstep group or a single independent package.
data Release = Release
  { policy :: VersionPolicy
  , packages :: NonEmpty Package
  } deriving (Eq, Show)

packageId :: Package -> String
packageId p = prettyShow (name p) ++ "-" ++ prettyShow (version p)
