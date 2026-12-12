module Fisher.EmbedCacheSpec (spec) where

import Control.Concurrent.Async (concurrently)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as U
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import Test.Hspec

import Fisher.EmbedCache
import Fisher.TestUtil (withTmp)

bitsOf :: U.Vector Double -> [Word64]
bitsOf = map castDoubleToWord64 . U.toList

spec :: Spec
spec = do
  it "places embed.db under the Fisher home" $
    embedCachePath "/h" `shouldBe` "/h/fisher/cache/embed.db"

  it "round-trips vectors bit-for-bit including negative, zero, and subnormal doubles" $
    withTmp $ \tmp -> do
      let dbPath = embedCachePath tmp
          v1 = U.fromList [0.0, -0.0, 1.0, -1.5, 5.0e-324, -2.225073858507201e-308, pi, -1.7976931348623157e308]
          v2 = U.fromList [0.25, -0.75, 1.0e-12]
      withEmbedCache dbPath $ \cache -> do
        storeBatch cache "bge-small" [("alpha", v1), ("beta", v2)]
      withEmbedCache dbPath $ \cache -> do
        got <- lookupBatch cache "bge-small" ["alpha", "beta"]
        Map.keys got `shouldBe` ["alpha", "beta"]
        fmap bitsOf (Map.lookup "alpha" got) `shouldBe` Just (bitsOf v1)
        fmap bitsOf (Map.lookup "beta" got) `shouldBe` Just (bitsOf v2)

  it "lookupBatch separates cache hits from misses and scopes keys by model name" $
    withTmp $ \tmp -> withEmbedCache (embedCachePath tmp) $ \cache -> do
      let va = U.fromList [1.0, 0.0, 0.0]
          vb = U.fromList [0.0, 1.0, 0.0]
          vaOther = U.fromList [0.0, 0.0, 1.0]
      storeBatch cache "model-a" [("text-1", va), ("text-2", vb)]
      storeBatch cache "model-b" [("text-1", vaOther)]

      resA <- lookupBatch cache "model-a" ["text-1", "text-2", "text-3"]
      resA `shouldBe` Map.fromList [("text-1", va), ("text-2", vb)]

      resB <- lookupBatch cache "model-b" ["text-1", "text-2"]
      resB `shouldBe` Map.fromList [("text-1", vaOther)]

  it "handles empty batches and large batches (>999 items) cleanly" $
    withTmp $ \tmp -> withEmbedCache (embedCachePath tmp) $ \cache -> do
      storeBatch cache "m" []
      emptyRes <- lookupBatch cache "m" []
      emptyRes `shouldBe` Map.empty

      let items = [(T.pack ("item-" <> show i), U.fromList [fromIntegral i, 1.0]) | i <- [1 .. 1050 :: Int]]
      storeBatch cache "m" items
      got <- lookupBatch cache "m" (map fst items <> ["missing-item"])
      Map.size got `shouldBe` 1050
      Map.lookup "item-1050" got `shouldBe` Just (U.fromList [1050.0, 1.0])
      Map.lookup "missing-item" got `shouldBe` Nothing

  it "supports concurrent writes and reads across WAL handles" $
    withTmp $ \tmp -> do
      let dbPath = embedCachePath tmp
          batchA = [(T.pack ("a-" <> show i), U.fromList [fromIntegral i, 0.5]) | i <- [1 .. 50 :: Int]]
          batchB = [(T.pack ("b-" <> show i), U.fromList [fromIntegral i, -0.5]) | i <- [1 .. 50 :: Int]]
      withEmbedCache dbPath $ \_ -> pure ()
      _ <-
        concurrently
          (withEmbedCache dbPath $ \c -> storeBatch c "m" batchA)
          (withEmbedCache dbPath $ \c -> storeBatch c "m" batchB)
      withEmbedCache dbPath $ \c -> do
        got <- lookupBatch c "m" (map fst batchA <> map fst batchB)
        Map.size got `shouldBe` 100
