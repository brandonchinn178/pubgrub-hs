{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedRecordDot #-}

module PubGrub.Solver.Incompatibilities (
  Incompatibilities',
  Incompatibilities,
  singleton,
  fromList,
) where

import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as HashMap
import Data.Hashable (Hashable)
import Data.Maybe (fromMaybe)
import GHC.Records (HasField (..))
import PubGrub.DependencyProvider qualified as DP
import PubGrub.Solver.Incompatibility (Incompatibility')
import PubGrub.Term (Term' (..))

type Incompatibilities provider =
  Incompatibilities'
    (DP.Package provider)
    (DP.Version provider)
    (DP.VersionRange provider)
    (DP.UnavailableError provider)

-- | A set of 'Incompatibility' values, indexed by package.
newtype Incompatibilities' package version range unavailErr
  = Incompatibilities
      ( HashMap
          package
          [Incompatibility' package version range unavailErr] -- Ordered newest -> oldest
      )

singleton ::
  (Hashable package) =>
  Incompatibility' package version range unavailErr ->
  Incompatibilities' package version range unavailErr
singleton incompat = fromList [incompat]

fromList ::
  (Hashable package) =>
  [Incompatibility' package version range unavailErr] ->
  Incompatibilities' package version range unavailErr
fromList = Incompatibilities . HashMap.fromListWith (<>) . concatMap indexed
 where
  indexed incompat =
    [ (term.package, [incompat])
    | term <- incompat.toList
    ]

-- | Get incompatibilities for the given package, ordered newest -> oldest.
instance
  (Hashable package) =>
  HasField
    "getOrdered"
    (Incompatibilities' package version range unavailErr)
    (package -> [Incompatibility' package version range unavailErr])
  where
  getField (Incompatibilities packages) package = HashMap.findWithDefault [] package packages

-- TODO: collapse identical dependencies from adjacent package versions into same incompatibility
instance
  (Hashable package) =>
  HasField
    "insert"
    (Incompatibilities' package version range unavailErr)
    ( Incompatibility' package version range unavailErr ->
      Incompatibilities' package version range unavailErr
    )
  where
  getField (Incompatibilities packages) incompat =
    Incompatibilities $ foldr (HashMap.alter insert) packages incompat.packages
   where
    insert = Just . (incompat :) . fromMaybe []
