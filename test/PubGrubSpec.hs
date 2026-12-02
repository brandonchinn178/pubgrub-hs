{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE NoFieldSelectors #-}

module PubGrubSpec (spec) where

import Data.Functor.Identity (runIdentity)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Version (Version, makeVersion, showVersion)
import KDL qualified
import PubGrub
import PubGrub.DependencyProvider (OfflineDependencyProvider (..))
import PubGrub.TestUtils.VersionRange (parseRange)
import PubGrub.VersionRange qualified as Range
import Skeletest
import System.FilePath (takeFileName, (</>))
import System.IO.Unsafe (unsafePerformIO)
import Text.Read (readMaybe)
import UnliftIO.Directory (listDirectory)

spec :: Spec
spec = do
  describe "fixtures" fixturesSpec

fixturesSpec :: Spec
fixturesSpec = unsafePerformIO $ do
  fixtures <- map (fixtureDir </>) <$> listDirectory fixtureDir
  pure $ mapM_ toSpec fixtures
 where
  fixtureDir = "test/fixtures/"
{-# OPAQUE fixturesSpec #-}

toSpec :: FilePath -> Spec
toSpec path = do
  it (takeFileName path) $ do
    test <-
      KDL.decodeFileWith fixtureDecoder path >>= \case
        Left e -> failTest . Text.unpack $ KDL.renderDecodeError e
        Right x -> pure x
    let provider =
          OfflineDependencyProvider . Map.fromListWith (<>) $
            [ (package, Map.singleton version (Map.toList deps))
            | (pkgId, deps) <- Map.toList test.dependencies
            , let (package, version) = fromMaybe (rootPackage, rootVersion) pkgId
            ]
    case runIdentity $ resolve provider rootPackage rootVersion of
      -- TODO: test failure output
      Left e -> failTest . show $ e
      Right x -> do
        showVersion <$> Map.delete rootPackage x `shouldBe` showVersion <$> test.result
 where
  rootPackage = "root"
  rootVersion = makeVersion [0, 0, 0]

data TestFixture = TestFixture
  { description :: Text
  -- ^ Unused, just a free-form text to provide details
  , dependencies :: Map (Maybe (Text, Version)) (Map Text Range.VersionRange)
  , result :: (Map Text Version)
  }

fixtureDecoder :: KDL.DocumentDecoder TestFixture
fixtureDecoder = KDL.document $ do
  description <- KDL.argAt "description"
  dependencies <- KDL.nodeWith "dependencies" . KDL.children $ do
    rootDeps <- KDL.nodeWith "root" $ KDL.children depsDecoder
    rest <-
      KDL.remainingNodesWith $ do
        versions <-
          KDL.oneOf
            [ (: []) <$> KDL.argWith versionDecoder
            , KDL.propWith "versions" versionsDecoder
            ]
        deps <- KDL.children depsDecoder
        pure (versions, deps)
    pure . Map.insert Nothing rootDeps . Map.fromList $
      [ (Just (name, version), deps)
      | (name, nodes) <- Map.toList rest
      , (versions, deps) <- nodes
      , version <- versions
      ]
  result <- KDL.nodeWith "result" . KDL.children $ do
    mapOf $ KDL.argWith versionDecoder
  pure TestFixture{..}
 where
  depsDecoder = mapOf $ KDL.argWith versionRangeDecoder
  versionDecoder =
    KDL.withDecoder KDL.string $ \s -> do
      case mapM (readMaybe . Text.unpack) $ Text.splitOn "." s of
        Just vs -> pure $ makeVersion vs
        Nothing -> KDL.failM $ "Invalid version: " <> s
  versionsDecoder =
    KDL.withDecoder KDL.string $ \s -> do
      case mapM (readMaybe . Text.unpack) $ Text.splitOn "-" s of
        Just [lo, hi] -> pure [makeVersion [v] | v <- [lo .. hi]]
        _ -> KDL.failM $ "Invalid versions: " <> s
  versionRangeDecoder =
    KDL.withDecoder KDL.string $ \s -> do
      maybe (KDL.failM $ "Invalid range: " <> s) pure $
        parseRange s

  -- https://github.com/brandonchinn178/kdl-hs/issues/51
  mapOf decoder =
    let firstNode = \case
          x : _ -> x
          [] -> error "KDL.remainingNodesWith unexpectedly returned an empty list"
     in fmap firstNode <$> KDL.remainingNodesWith decoder
