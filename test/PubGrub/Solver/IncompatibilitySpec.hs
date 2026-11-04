{-# LANGUAGE DisambiguateRecordFields #-}

module PubGrub.Solver.IncompatibilitySpec (spec) where

import Data.Version (Version)
import PubGrub.Error qualified as Source
import PubGrub.Solver.Incompatibility
import PubGrub.Term qualified as Term
import PubGrub.TestUtils.VersionRange (rangeCaret, rangeGTE)
import PubGrub.VersionRange (VersionRange)
import PubGrub.VersionRange qualified as VersionRange
import Skeletest

spec :: Spec
spec = do
  spec_getSatisfiability

spec_getSatisfiability :: Spec
spec_getSatisfiability = do
  describe "getSatisfiability" $ do
    it "returns Satisfies if set of terms satisfies incompatibility" $ do
      let terms =
            [ Term.new "foo" (rangeCaret [1])
            , Term.new "bar" (rangeCaret [2])
            , Term.new "baz" (rangeCaret [3])
            ]
          incompat =
            fromTerms
              [ Term.new "foo" (rangeGTE [1]) -- satisfies
              , Term.new "bar" (rangeGTE [2]) -- satisfies
              , Term.new "baz" (rangeGTE [3]) -- satisfies
              ]
      getSatisfiability terms incompat `shouldBe` Satisfies

    it "returns Contradicts if set of terms contradicts incompatibility" $ do
      let terms =
            [ Term.new "foo" (rangeCaret [1])
            , Term.new "bar" (rangeCaret [2])
            , Term.new "baz" (rangeCaret [3])
            ]
          incompat =
            fromTerms
              [ Term.new "foo" (rangeGTE [1]) -- satisfies
              , Term.new "bar" (rangeGTE [3]) -- contradicts
              , Term.new "baz" (rangeGTE [4]) -- contradicts
              ]
      getSatisfiability terms incompat `shouldBe` Contradicts

    it "returns AlmostSatisfies if set of terms almost satisfies incompatibility" $ do
      let terms =
            [ Term.new "foo" (rangeCaret [1])
            , Term.new "bar" (rangeCaret [2])
            , Term.new "baz" (rangeGTE [0])
            ]
          incompat =
            fromTerms
              [ Term.new "foo" (rangeGTE [1]) -- satisfies
              , Term.new "bar" (rangeGTE [2]) -- satisfies
              , Term.new "baz" (rangeCaret [1]) -- inconclusive
              ]
      getSatisfiability terms incompat `shouldBe` AlmostSatisfies (Term.new "baz" (rangeCaret [1]))

    it "returns Inconclusive if set of terms is inconclusive for incompatibility" $ do
      let terms =
            [ Term.new "foo" (rangeCaret [1])
            , Term.new "bar" (rangeGTE [0])
            , Term.new "baz" (rangeGTE [0])
            ]
          incompat =
            fromTerms
              [ Term.new "foo" (rangeGTE [1]) -- satisfies
              , Term.new "bar" (rangeCaret [1]) -- inconclusive
              , Term.new "baz" (rangeCaret [1]) -- inconclusive
              ]
      getSatisfiability terms incompat `shouldBe` Inconclusive

{----- Helpers -----}

fromTerms ::
  [Term.Term' String VersionRange] ->
  Incompatibility' String Version VersionRange String
fromTerms terms =
  fromSource
    Source.DerivedIncompat
      { terms
      , cause1 = cause
      , cause2 = cause
      }
 where
  -- Not used; shouldn't really matter. But it must not be bottom, in case
  -- it's displayed in a test failure.
  cause =
    Source.CustomIncompat
      { package = ""
      , range = VersionRange.empty
      , source = ""
      }
