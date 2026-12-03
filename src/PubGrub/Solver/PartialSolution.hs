{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE NoFieldSelectors #-}

module PubGrub.Solver.PartialSolution (
  -- * PartialSolution
  PartialSolution,
  PartialSolution',

  -- ** Constructors
  empty,

  -- * Assignment
  Assignment,
  Assignment' (..),
  AssignmentDecision,
  AssignmentDecision' (..),
  AssignmentDerivation,
  AssignmentDerivation' (..),

  -- ** Queries
  splitWhenSatisfied,
) where

import Data.Foldable qualified as Seq (toList)
import Data.Map.Lazy qualified as Lazy (Map)
import Data.Map.Lazy qualified as Lazy.Map
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Sequence (Seq)
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Word (Word32)
import GHC.Records (HasField (..))
import PubGrub.DependencyProvider qualified as DP
import PubGrub.Solver.Incompatibility (Incompatibility')
import PubGrub.Solver.Incompatibility qualified as Incompatibility
import PubGrub.Term (Term')
import PubGrub.Term qualified as Term
import PubGrub.VersionRange (IsVersionRange)
import PubGrub.VersionRange qualified as VersionRange

type PartialSolution provider =
  PartialSolution'
    (DP.Package provider)
    (DP.Version provider)
    (DP.VersionRange provider)
    (DP.UnavailableError provider)

-- | An ordered list of assignments representing PubGrub's current best guess
-- about what's true for the eventual set of package versions that will comprise
-- the total solution. The solver continuously modifies its partial solution as
-- it progresses through the search space.
data PartialSolution' package version range unavailErr
  = PartialSolution
  { _assignments :: Seq (Assignment' package version range unavailErr)
  , _currDecisionLevel :: ~DecisionLevel
  -- ^ Invariant: currDecisionLevel = length (filter isDecision assignments)
  , _cachedTerms :: ~(Lazy.Map package (Term' package range))
  -- ^ Cached intersection of all terms for each package in assignments.
  --
  -- Invariant: cachedTerms = Map.fromListWith (.intersect) [(a.package, a.term) | a <- assignments]
  }
  deriving (Show, Eq)

recomputeInvariants ::
  (Ord package, IsVersionRange range, version ~ VersionRange.Version range) =>
  PartialSolution' package version range unavailErr ->
  PartialSolution' package version range unavailErr
recomputeInvariants partialSolution =
  partialSolution
    { _currDecisionLevel = fromIntegral . length $ Seq.filter (.isDecision) partialSolution.assignments
    , _cachedTerms = Lazy.Map.fromListWith (.intersect) [(a.package, a.term) | a <- Seq.toList partialSolution.assignments]
    }

type Assignment provider =
  Assignment'
    (DP.Package provider)
    (DP.Version provider)
    (DP.VersionRange provider)

data Assignment' package version range unavailErr
  = Assignment_Decision (AssignmentDecision' package version)
  | Assignment_Derivation (AssignmentDerivation' package version range unavailErr)
  deriving (Show, Eq)

type AssignmentDecision provider =
  AssignmentDecision' (DP.Package provider) (DP.Version provider)

-- | An assignment that selects individual package versions.
--
-- It represents guesses PubGrub has made about versions that might work.
data AssignmentDecision' package version
  = AssignmentDecision
  { package :: package
  , version :: version
  , decisionLevel :: DecisionLevel
  }
  deriving (Show, Eq)

type AssignmentDerivation provider =
  AssignmentDerivation' (DP.Package provider) (DP.VersionRange provider)

-- | An assignment that selects version ranges.
--
-- It represents terms that must be true given the previous assignments in the
-- partial solution and any incompatibilities we know about.
data AssignmentDerivation' package version range unavailErr
  = AssignmentDerivation
  { term :: Term' package range
  , cause :: Incompatibility' package version range unavailErr
  , decisionLevel :: DecisionLevel
  }
  deriving (Show, Eq)

-- | The number of decisions at or before it in the partial solution.
--
-- This is used to determine how far back to look for root causes during
-- conflict resolution, and how far back to jump when a conflict is found.
type DecisionLevel = Word32

{----- PartialSolution API -----}

empty :: PartialSolution' package version range unavailErr
empty =
  PartialSolution
    { _assignments = Seq.empty
    , _currDecisionLevel = 0
    , _cachedTerms = Lazy.Map.empty
    }

instance
  HasField
    "assignments"
    (PartialSolution' package version range unavailErr)
    (Seq (Assignment' package version range unavailErr))
  where
  getField = (._assignments)

instance
  (Ord package) =>
  HasField
    "totalSolution"
    (PartialSolution' package version range unavailErr)
    (Map package version)
  where
  getField partialSolution =
    Map.fromList
      [ (a.package, a.version)
      | Assignment_Decision a <- Seq.toList partialSolution.assignments
      ]

instance
  (Ord package, IsVersionRange range, version ~ VersionRange.Version range) =>
  HasField
    "filter"
    (PartialSolution' package version range unavailErr)
    ( (Assignment' package version range unavailErr -> Bool) ->
      PartialSolution' package version range unavailErr
    )
  where
  getField partialSolution f = recomputeInvariants partialSolution{_assignments = assignments}
   where
    assignments = Seq.filter f partialSolution.assignments

instance
  (Ord package, IsVersionRange range) =>
  HasField
    "addDerivation"
    (PartialSolution' package version range unavailErr)
    ( Term' package range ->
      Incompatibility' package version range unavailErr ->
      PartialSolution' package version range unavailErr
    )
  where
  getField partialSolution term cause =
    partialSolution
      { _assignments = partialSolution.assignments Seq.|> Assignment_Derivation newDerivation
      , _cachedTerms = Lazy.Map.insertWith (.intersect) term.package term partialSolution._cachedTerms
      }
   where
    newDerivation =
      AssignmentDerivation
        { term
        , cause
        , decisionLevel = partialSolution._currDecisionLevel
        }

instance
  (Ord package, IsVersionRange range, version ~ VersionRange.Version range) =>
  HasField
    "addDecision"
    (PartialSolution' package version range unavailErr)
    ( package ->
      version ->
      PartialSolution' package version range unavailErr
    )
  where
  getField partialSolution package version =
    partialSolution
      { _assignments = partialSolution.assignments Seq.|> Assignment_Decision newDecision
      , _currDecisionLevel = level
      , _cachedTerms = Lazy.Map.insertWith (.intersect) package term partialSolution._cachedTerms
      }
   where
    level = partialSolution._currDecisionLevel + 1
    term = Term.new package (VersionRange.singleton version)
    newDecision =
      AssignmentDecision
        { package
        , version
        , decisionLevel = level
        }

instance
  (Ord package, IsVersionRange range, version ~ VersionRange.Version range) =>
  HasField
    "getSatisfiability"
    (PartialSolution' package version range unavailErr)
    ( Incompatibility' package version range unavailErr ->
      Incompatibility.Satisfiability' package range
    )
  where
  getField partialSolution incompat =
    Incompatibility.getSatisfiability terms incompat
   where
    terms =
      [ term
      | package <- map (.package) incompat.toList
      , Just term <- pure $ Lazy.Map.lookup package partialSolution._cachedTerms
      ]

{----- Assignment API -----}

instance HasField "isDecision" (Assignment' package version range unavailErr) Bool where
  getField = \case
    Assignment_Decision{} -> True
    _ -> False

instance HasField "decisionLevel" (Assignment' package version range unavailErr) DecisionLevel where
  getField = \case
    Assignment_Decision assignment -> assignment.decisionLevel
    Assignment_Derivation assignment -> assignment.decisionLevel

instance HasField "package" (Assignment' package version range unavailErr) package where
  getField = \case
    Assignment_Decision assignment -> assignment.package
    Assignment_Derivation assignment -> assignment.term.package

instance
  (IsVersionRange range, version ~ VersionRange.Version range) =>
  HasField
    "term"
    (Assignment' package version range unavailErr)
    (Term' package range)
  where
  getField = \case
    Assignment_Decision assignment -> Term.new assignment.package (VersionRange.singleton assignment.version)
    Assignment_Derivation assignment -> assignment.term

-- | @splitWhenSatisfied incompat terms0 assignments@ returns
-- @Just (prefix, term)@, where:
--
--   * @prefix <> [term] `isPrefixOf` assignments@
--   * @terms0 <> prefix `satisfies` incompat /= Satisfies@
--   * @terms0 <> prefix <> [term] `satisfies` incompat == Satisfies@
--
-- Returns @Nothing@ if @assignments@ does not satisfy @incompat@.
splitWhenSatisfied ::
  (Ord package, IsVersionRange range, version ~ VersionRange.Version range) =>
  Incompatibility' package version range unavailErr ->
  Map package (Term' package range) ->
  Seq (Assignment' package version range unavailErr) ->
  Maybe
    ( Seq (Assignment' package version range unavailErr)
    , Assignment' package version range unavailErr
    )
splitWhenSatisfied incompat terms0 assignments0 = go 0 terms0 assignments0
 where
  incompatPkgs = Set.fromList incompat.packages

  go _ _ Seq.Empty = Nothing
  go !i !terms (a Seq.:<| rest)
    | a.package `Set.member` incompatPkgs =
        let terms' = Map.insertWith (.intersect) a.package a.term terms
            filteredTerms = Map.elems $ Map.restrictKeys terms' incompatPkgs
         in case Incompatibility.getSatisfiability filteredTerms incompat of
              Incompatibility.Satisfies -> Just (Seq.take i assignments0, a)
              _ -> go (i + 1) terms' rest
    | otherwise =
        go (i + 1) terms rest
