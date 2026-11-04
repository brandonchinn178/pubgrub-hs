{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}

module PubGrub.Error (
  PubGrubError,
  PubGrubError' (..),

  -- * DerivationGraph
  DerivationGraph,
  DerivationGraph' (..),
  reportDerivationGraph,
) where

import Data.Text (Text)
import PubGrub.DependencyProvider qualified as DP
import PubGrub.Term (Term')

type PubGrubError provider =
  PubGrubError'
    (DP.Package provider)
    (DP.Version provider)
    (DP.VersionRange provider)
    (DP.UnavailableError provider)
    (DP.ResolutionError provider)

data PubGrubError' package version range unavailErr err
  = NoSolution (DerivationGraph' package version range unavailErr)
  | RetrieveDepsError
      { package :: package
      , version :: version
      , source :: err
      }
  | ChooseVersionError
      { package :: package
      , source :: err
      }
  | ShouldCancelError err
  deriving (Show, Eq)

type DerivationGraph provider =
  DerivationGraph'
    (DP.Package provider)
    (DP.Version provider)
    (DP.VersionRange provider)
    (DP.UnavailableError provider)

-- | Derivation graph explaining why solving the dependencies of our root
-- package is impossible.
data DerivationGraph' package version range unavailErr
  = -- | Incompatibility derived from other incompatibilities.
    DerivedIncompat
      { terms :: [Term' package range]
      , cause1 :: ~(DerivationGraph' package version range unavailErr)
      , cause2 :: ~(DerivationGraph' package version range unavailErr)
      }
  | -- | Initial incompatibility aiming at picking the root package for the first decision.
    NotRootIncompat
      { package :: package
      , version :: version
      }
  | -- | There are no versions in the given set for this package.
    NoVersionsIncompat
      { package :: package
      , range :: range
      }
  | -- | Incompatibility coming from the dependencies of a given package.
    IncompatFromDependency
      { parent :: (package, range)
      -- ^ @foo == 1@, in @foo == 1 depends on bar > 2@
      , dependency :: (package, range)
      -- ^ @bar > 2@, in @foo == 1 depends on bar > 2@
      }
  | -- | The package is unusable for reasons outside pubgrub.
    CustomIncompat
      { package :: package
      , range :: range
      , source :: unavailErr
      }
  deriving (Show, Eq)

-- TODO: implement error reporting
reportDerivationGraph ::
  DerivationGraph' package version range unavailErr ->
  Text
reportDerivationGraph = error "TODO: reportDerivationGraph"
