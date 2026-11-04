{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DisambiguateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE NoFieldSelectors #-}

module PubGrub.Solver.Incompatibility (
  Incompatibility,
  Incompatibility',
  fromSource,

  -- * Satisfiability
  Satisfiability,
  Satisfiability' (..),
  getSatisfiability,
) where

import Data.Map.Merge.Strict qualified as Map
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import GHC.Records (HasField (..))
import PubGrub.DependencyProvider qualified as DP
import PubGrub.Error qualified as Source
import PubGrub.Term (Term')
import PubGrub.Term qualified as Term
import PubGrub.VersionRange (IsVersionRange)
import PubGrub.VersionRange qualified as VersionRange

type Incompatibility provider =
  Incompatibility'
    (DP.Package provider)
    (DP.Version provider)
    (DP.VersionRange provider)
    (DP.UnavailableError provider)

data Incompatibility' package version range unavailErr
  = Incompatibility
  { terms :: Map package (Term' package range)
  -- ^ Invariant: key == term.package
  , _source :: ~(Source.DerivationGraph' package version range unavailErr)
  }
  deriving (Show, Eq)

fromSource ::
  (Ord package, IsVersionRange range, version ~ VersionRange.Version range) =>
  Source.DerivationGraph' package version range unavailErr ->
  Incompatibility' package version range unavailErr
fromSource source = Incompatibility{terms, _source = source}
 where
  terms =
    case source of
      Source.DerivedIncompat{terms = ts} -> Map.fromList [(t.package, t) | t <- ts]
      Source.NotRootIncompat{package, version} -> (.negated) <$> single (package, VersionRange.singleton version)
      Source.NoVersionsIncompat{package, range} -> single (package, range)
      Source.IncompatFromDependency{parent, dependency} ->
        mconcat
          [ single parent
          , (.negated) <$> single dependency
          ]
      Source.CustomIncompat{package, range} -> single (package, range)
  single (package, range) = Map.singleton package $ Term.new package range

instance
  HasField
    "source"
    (Incompatibility' package version range unavailErr)
    (Source.DerivationGraph' package version range unavailErr)
  where
  getField = (._source)

instance
  HasField
    "toList"
    (Incompatibility' package version range unavailErr)
    [Term' package range]
  where
  getField Incompatibility{terms} = Map.elems terms

instance
  HasField
    "packages"
    (Incompatibility' package version range unavailErr)
    [package]
  where
  getField = map (.package) . (.toList)

instance
  (Ord package) =>
  HasField
    "insert"
    (Incompatibility' package version range unavailErr)
    (Term' package range -> Incompatibility' package version range unavailErr)
  where
  getField incompat term = incompat{terms = Map.insert term.package term incompat.terms}

instance
  (Ord package, IsVersionRange range) =>
  HasField
    "merge"
    (Incompatibility' package version range unavailErr)
    ( Incompatibility' package version range unavailErr ->
      Incompatibility' package version range unavailErr
    )
  where
  getField incompat1 incompat2 =
    Incompatibility
      { terms
      , _source =
          Source.DerivedIncompat
            { terms = Map.elems terms
            , cause1 = incompat1.source
            , cause2 = incompat2.source
            }
      }
   where
    terms =
      Map.merge
        Map.preserveMissing
        Map.preserveMissing
        (Map.zipWithMatched $ \_ t1 t2 -> t1.intersect t2)
        incompat1.terms
        incompat2.terms

instance
  (Ord package) =>
  HasField
    "get"
    (Incompatibility' package version range unavailErr)
    (package -> Maybe (Term' package range))
  where
  getField Incompatibility{terms} = flip Map.lookup terms

instance
  (Ord package) =>
  HasField
    "delete"
    (Incompatibility' package version range unavailErr)
    (package -> Incompatibility' package version range unavailErr)
  where
  getField incompat package = incompat{terms = Map.delete package incompat.terms}

{----- Satisfiability -----}

type Satisfiability provider = Satisfiability' (DP.Package provider) (DP.VersionRange provider)

data Satisfiability' package range
  = Satisfies
  | AlmostSatisfies (Term' package range)
  | Contradicts
  | Inconclusive
  deriving (Show, Eq)

getSatisfiability ::
  (Eq package, IsVersionRange range) =>
  [Term' package range] ->
  Incompatibility' package version range unavailErr ->
  Satisfiability' package range
getSatisfiability terms Incompatibility{terms = packageTerms} =
  go [] (Map.elems packageTerms)
 where
  go unsatisfiedTerms = \case
    term : rest ->
      case terms `Term.satisfies` term of
        Just False -> Contradicts
        Just True -> go unsatisfiedTerms rest
        Nothing -> go (term : unsatisfiedTerms) rest
    [] ->
      case unsatisfiedTerms of
        [] -> Satisfies
        [term] -> AlmostSatisfies term
        _ -> Inconclusive
