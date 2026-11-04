{-# LANGUAGE DataKinds #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE NoFieldSelectors #-}

module PubGrub.Term (
  Term,
  Term' (..),
  TermSign (..),

  -- * Constructors
  new,
  any,

  -- * API
  (\\),
  satisfies,
) where

import Data.Foldable1 (foldr1)
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Records (HasField (..))
import PubGrub.DependencyProvider qualified as DP
import PubGrub.VersionRange (IsVersionRange)
import PubGrub.VersionRange qualified as VersionRange
import Prelude hiding (any, foldr1, negate)

type Term provider = Term' (DP.Package provider) (DP.VersionRange provider)

-- | A positive or negative expression regarding a set of versions.
--
-- @Term{sign = Positive, range = range}@ and
-- @Term{sign = Negative, range = complement range}@ are not equivalent:
--
--   * @Term{sign = Positive, range = range}@ is satisfied if the package is
--     selected AND the selected version is in @range@.
--   * @Term{sign = Negative, range = complement range}@ is satisfied if the
--     package is not selected OR the selected version is in @range@.
--
-- A @Positive@ term in the partial solution requires a version to be selected,
-- but a @Negative@ term allows for a solution that does not have that package
-- selected. Specifically, @Term{sign = Positive, range = empty}@ means that
-- there was a conflict (we need to select a version for the package but can’t
-- pick any), while @Term{sign = Negative, range = full}@ would mean it is fine
-- as long as we don’t select the package.
data Term' package range = Term
  { sign :: TermSign
  , package :: package
  , range :: range
  }
  deriving (Show, Eq)

data TermSign
  = Positive
  | Negative
  deriving (Show, Eq)

-- | A term that's satisfied when the given package is selected at a version
-- within the given range.
new :: package -> range -> Term' package range
new package range = Term{sign = Positive, ..}

-- | A term that's always satisfied (whether package is selected or not).
any :: (IsVersionRange range) => package -> Term' package range
any package = Term{sign = Negative, package, range = VersionRange.empty}

{----- API -----}

instance HasField "negated" (Term' package range) (Term' package range) where
  getField term = term{sign = negate term.sign}
   where
    negate = \case
      Positive -> Negative
      Negative -> Positive

-- | Intersect the two 'Term''s.
--
-- Caller should ensure the two terms have the same package; this operation
-- is undefined if they're different.
instance
  (IsVersionRange range) =>
  HasField
    "intersect"
    (Term' package range)
    (Term' package range -> Term' package range)
  where
  getField t1 t2 = t1{sign = sign', range = range'}
   where
    (sign', range') =
      case ((t1.sign, t1.range), (t2.sign, t2.range)) of
        ((Positive, r1), (Positive, r2)) -> (Positive, VersionRange.intersection r1 r2)
        ((Positive, p), (Negative, n)) -> (Positive, p VersionRange.\\ n)
        ((Negative, n), (Positive, p)) -> (Positive, p VersionRange.\\ n)
        ((Negative, r1), (Negative, r2)) -> (Negative, VersionRange.union r1 r2)

-- | Return the set difference between the two terms.
--
-- Caller should ensure the two terms have the same package; this operation
-- is undefined if they're different.
(\\) ::
  (IsVersionRange range) =>
  Term' package range ->
  Term' package range ->
  Term' package range
t1 \\ t2 = t1.intersect t2.negated

satisfies ::
  forall package range.
  (Eq package, IsVersionRange range) =>
  [Term' package range] ->
  Term' package range ->
  Maybe Bool
otherTerms `satisfies` term =
  case otherTermIntersection of
    Term{sign = Positive, range = other}
      | term.sign == Negative && term.range == VersionRange.empty -> Just True
      | other `VersionRange.isSubsetOf` term.range -> Just (resolve True)
      | VersionRange.isDisjoint other term.range -> Just (resolve False)
      | otherwise -> Nothing
    Term{sign = Negative, range = other}
      | term.range `VersionRange.isSubsetOf` other -> Just (resolve False)
      | otherwise -> Nothing
 where
  resolve = case term.sign of
    Positive -> id
    Negative -> not

  otherTermIntersection =
    maybe (any term.package) (foldr1 (.intersect)) . NonEmpty.nonEmpty $
      [ other
      | other <- otherTerms
      , other.package == term.package
      ]
