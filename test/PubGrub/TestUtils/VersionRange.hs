{-# LANGUAGE LambdaCase #-}

module PubGrub.TestUtils.VersionRange (
  -- * Constructors
  rangeGTE,
  rangeLT,
  rangeCaret,

  -- * Parser
  parseRange,

  -- * Property tests
  genVersionRange,
) where

import Control.Monad.Combinators.Expr qualified as Combinators
import Data.Functor (($>))
import Data.Interval qualified as Interval
import Data.IntervalSet qualified as IntervalSet
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Version (makeVersion)
import Data.Version qualified as Version
import PubGrub.VersionRange (VersionRange (..), makeRange)
import PubGrub.VersionRange qualified as VersionRange
import Skeletest (Gen)
import Skeletest.Prop.Gen qualified as Gen
import Skeletest.Prop.Range qualified as Range
import Text.ParserCombinators.ReadP (readP_to_S, (+++))
import Text.ParserCombinators.ReadP qualified as ReadP

rangeGTE :: [Int] -> VersionRange
rangeGTE v = makeRange $ Interval.Finite (makeVersion v) Interval.<=..< Interval.PosInf

rangeLT :: [Int] -> VersionRange
rangeLT v = makeRange $ Interval.NegInf Interval.<..< Interval.Finite (makeVersion v)

rangeCaret :: [Int] -> VersionRange
rangeCaret = \case
  v : vs ->
    let lo = Interval.Finite . makeVersion $ v : vs
        hi = Interval.Finite . makeVersion $ v + 1 : map (const 0) vs
     in makeRange $ lo Interval.<=..< hi
  _ -> error "rangeCaret got an empty version"

parseRange :: Text -> Maybe VersionRange
parseRange = listToMaybe . mapMaybe getFullMatch . readP_to_S parse . Text.unpack
 where
  getFullMatch = \case
    (a, "") -> Just a
    _ -> Nothing

  parse = parseFull +++ parseRangeExpr
  parseFull = VersionRange.full <$ ReadP.string "*"
  parseRangeExpr =
    Combinators.makeExprParser
      ( ReadP.choice
          [ ReadP.between (token "(") (token ")") parseRangeExpr
          , parseRangeExprSingle
          ]
      )
      [
        [ Combinators.InfixL (VersionRange.intersection <$ token "&&")
        , Combinators.InfixL (VersionRange.union <$ token "||")
        ]
      ]
  parseRangeExprSingle = do
    op <-
      ReadP.choice
        [ token "<" $> \v -> makeRange $ Interval.NegInf Interval.<..< Interval.Finite v
        , token "<=" $> \v -> makeRange $ Interval.NegInf Interval.<..<= Interval.Finite v
        , token "!=" $> \v -> VersionRange.complement $ VersionRange.singleton v
        , token "==" $> \v -> VersionRange.singleton v
        , token ">" $> \v -> makeRange $ Interval.Finite v Interval.<..< Interval.PosInf
        , token ">=" $> \v -> makeRange $ Interval.Finite v Interval.<=..< Interval.PosInf
        ]
    version <- Version.parseVersion <* ReadP.skipSpaces
    pure $ op version

  token s = ReadP.string s <* ReadP.skipSpaces

genVersionRange :: Gen VersionRange
genVersionRange = VersionRange . IntervalSet.fromList <$> genIntervals
 where
  genIntervals = Gen.list (Range.linear 0 5) $ genInterval genVersion
  genVersion = makeVersion <$> Gen.list (Range.linear 1 4) (Gen.int (Range.linear 0 100))

genInterval :: (Ord a) => Gen a -> Gen (Interval.Interval a)
genInterval g =
  Gen.frequency
    [ -- Whole
      freq 1 $ do
        pure Interval.whole
    , -- Empty
      freq 1 $ do
        pure Interval.empty
    , -- Point !r
      freq 1 $ do
        x <- g
        pure $ Interval.Finite x Interval.<=..<= Interval.Finite x
    , -- LessThan !r
      freq 5 $ do
        x <- g
        pure $ Interval.NegInf Interval.<..< Interval.Finite x
    , -- LessOrEqual !r
      freq 5 $ do
        x <- g
        pure $ Interval.NegInf Interval.<..<= Interval.Finite x
    , -- GreaterThan !r
      freq 5 $ do
        x <- g
        pure $ Interval.Finite x Interval.<..< Interval.PosInf
    , -- GreaterOrEqual !r
      freq 5 $ do
        x <- g
        pure $ Interval.Finite x Interval.<=..< Interval.PosInf
    , -- BothClosed !r !r
      freq 5 $ do
        lo <- g
        hi <- g
        pure $ Interval.Finite lo Interval.<=..<= Interval.Finite hi
    , -- LeftOpen !r !r
      freq 5 $ do
        lo <- g
        hi <- g
        pure $ Interval.Finite lo Interval.<..<= Interval.Finite hi
    , -- RightOpen !r !r
      freq 5 $ do
        lo <- g
        hi <- g
        pure $ Interval.Finite lo Interval.<=..< Interval.Finite hi
    , -- BothOpen !r !r
      freq 5 $ do
        lo <- g
        hi <- g
        pure $ Interval.Finite lo Interval.<..< Interval.Finite hi
    ]
 where
  freq = (,)
