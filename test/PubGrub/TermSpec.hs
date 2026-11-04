{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE TypeFamilies #-}

module PubGrub.TermSpec (spec) where

import PubGrub.Term
import PubGrub.TestUtils.VersionRange (rangeCaret, rangeGTE, rangeLT)
import PubGrub.VersionRange (VersionRange)
import Skeletest
import Prelude hiding (any)

spec :: Spec
spec = do
  spec_satisfies

spec_satisfies :: Spec
spec_satisfies = do
  describe "satisfies" $ do
    examples

    it "Empty set `satisfies` new term ==> inconclusive" $ do
      [] `satisfies` new "foo" (rangeCaret [100]) `shouldBe` Nothing

    it "Empty set `satisfies` any term ==> True" $ do
      [] `satisfies` any @VersionRange "foo" `shouldBe` Just True

    it "ignores terms for different packages" $ do
      let terms =
            [ new "bar" (rangeGTE [2]) -- If this were "foo", it would return (Just False)
            , new "foo" (rangeLT [3])
            ]
      terms `satisfies` new "foo" (rangeCaret [1]) `shouldBe` Nothing
 where
  -- https://github.com/dart-lang/pub/blob/master/doc/solver.md#term
  examples = do
    it "{foo >=1.0.0, foo <2.0.0} `satisfies` foo ^1.0.0 ==> Just True" $ do
      let terms =
            [ new "foo" (rangeGTE [1, 0, 0])
            , new "foo" (rangeLT [2, 0, 0])
            ]
      terms `satisfies` new "foo" (rangeCaret [1, 0, 0]) `shouldBe` Just True

    it "{foo ^1.5.0} `satisfies` not foo ^1.0.0 ==> Just False" $ do
      let terms =
            [ new "foo" (rangeCaret [1, 5, 0])
            ]
      terms `satisfies` (new "foo" (rangeCaret [1, 0, 0])).negated `shouldBe` Just False

    it "{foo ^1.0.0} `satisfies` foo ^1.5.0 ==> Nothing" $ do
      let terms =
            [ new "foo" (rangeCaret [1, 0, 0])
            ]
      terms `satisfies` new "foo" (rangeCaret [1, 5, 0]) `shouldBe` Nothing
