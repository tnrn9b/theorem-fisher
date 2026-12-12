-- | Strategy-independent SpillStore: atomic disk spill, zero-disk replay mode,
-- line slicing, grep_pattern regex search, and scMaxReadChars capping.
module Fisher.Agent.Context.SpillStoreSpec (spec) where

import Data.Either (isLeft)
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.FilePath (takeDirectory, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Agent.Context.SpillStore
import Fisher.Py.Value

spec :: Spec
spec = describe "SpillStore" $ do
  it "spillToolResult spills oversized payloads atomically to disk, skips small payloads and read_stored/recall, and reloads from disk on fresh SpillStore" $
    withSystemTempDirectory "fisher-spill" $ \root -> do
      let defCfg = defaultSpillConfig root "sess_01"
      scWriteDisk defCfg `shouldBe` True
      scThresholdChars defCfg `shouldBe` 8000
      scPreviewChars defCfg `shouldBe` 1500
      scMaxReadChars defCfg `shouldBe` 12000
      scDir defCfg `shouldBe` (root </> "fisher" </> "artifacts" </> "sess_01")

      let cfg = defCfg {scThresholdChars = 200, scPreviewChars = 80, scMaxReadChars = 500}
      store <- newSpillStore cfg

      -- Small payload is not spilled and creates no files
      let small = T.replicate 100 "a"
      (outSmall, mSmall) <- spillToolResult store "call_small" "terminal" small
      outSmall `shouldBe` small
      mSmall `shouldBe` Nothing
      doesDirectoryExist (scDir cfg) `shouldReturn` False

      -- Oversized results of read_stored and recall are never spilled
      let big = T.intercalate "\n" ["line " <> T.pack (show i) <> " payload data here" | i <- [1 .. 40 :: Int]]
      (outRs, mRs) <- spillToolResult store "call_rs" "read_stored" big
      outRs `shouldBe` big
      mRs `shouldBe` Nothing
      (outRc, mRc) <- spillToolResult store "call_rc" "recall" big
      outRc `shouldBe` big
      mRc `shouldBe` Nothing

      -- Oversized payload from normal tool spills atomically to disk
      (shown, mEntry) <- spillToolResult store "call_42" "terminal" big
      case mEntry of
        Nothing -> expectationFailure "expected oversized payload to spill"
        Just entry -> do
          seCallId entry `shouldBe` "call_42"
          seToolName entry `shouldBe` "terminal"
          seCharCount entry `shouldBe` T.length big
          seLineCount entry `shouldBe` 40
          seContent entry `shouldBe` big
          case sePath entry of
            Nothing -> expectationFailure "expected disk spill path"
            Just p -> do
              takeDirectory p `shouldBe` scDir cfg
              doesFileExist p `shouldReturn` True
          "[stored:stored:call_42 (" `T.isInfixOf` shown `shouldBe` True
          "tool=terminal" `T.isInfixOf` shown `shouldBe` True
          "read_stored(\"stored:call_42\"" `T.isInfixOf` shown `shouldBe` True

      -- Reload from disk on a fresh SpillStore instance
      fresh <- newSpillStore cfg
      sliced <- readSpilled fresh "stored:call_42" 3 5 Nothing
      sliced `shouldBe` "L3: line 3 payload data here\nL4: line 4 payload data here\nL5: line 5 payload data here"
      -- Optional stored: prefix omitted also works
      slicedNoPrefix <- readSpilled fresh "call_42" 3 3 Nothing
      slicedNoPrefix `shouldBe` "L3: line 3 payload data here"

      -- Path traversal in callId is sanitized inside scDir and still reloads
      (_, mTrav) <- spillToolResult store "../../escape/evil" "terminal" big
      case mTrav of
        Nothing -> expectationFailure "expected traversal callId to spill"
        Just entry -> case sePath entry of
          Nothing -> expectationFailure "expected disk spill path for sanitized callId"
          Just p -> do
            takeDirectory p `shouldBe` scDir cfg
            doesFileExist p `shouldReturn` True
      travRead <- readSpilled fresh "stored:../../escape/evil" 1 1 Nothing
      travRead `shouldBe` "L1: line 1 payload data here"

      -- Schema exposes read_stored with grep_pattern
      (get "function" spillReadStoredSchema >>= get "name") `shouldBe` Just (PStr "read_stored")
      (get "function" spillReadStoredSchema >>= get "parameters" >>= get "properties" >>= get "grep_pattern" >>= get "type")
        `shouldBe` Just (PStr "string")

  it "spillToolResult with scWriteDisk=False performs zero disk writes while readSpilled serves line slices and grep_pattern matches from memory" $
    withSystemTempDirectory "fisher-spill-mem" $ \root -> do
      let cfg = (defaultSpillConfig root "replay_sess")
            { scWriteDisk = False
            , scThresholdChars = 100
            , scPreviewChars = 50
            , scMaxReadChars = 500
            }
      store <- newSpillStore cfg
      let body = T.intercalate "\n"
            [ "alpha line one with extra padding text"
            , "beta line two with extra padding text"
            , "gamma TARGET_LEMMA line three padding"
            , "delta line four with extra padding text"
            , "epsilon target_lemma line five padding"
            ]
      (shown, mEntry) <- spillToolResult store "call_mem_1" "lean_build" body
      case mEntry of
        Nothing -> expectationFailure "expected spill in memory"
        Just entry -> do
          seContent entry `shouldBe` body
          sePath entry `shouldBe` Nothing
      "[stored:stored:call_mem_1" `T.isInfixOf` shown `shouldBe` True
      -- Zero disk writes: scDir must not even be created
      doesDirectoryExist (scDir cfg) `shouldReturn` False

      -- Line slices served from memory
      sliceOut <- readSpilled store "stored:call_mem_1" 2 3 Nothing
      sliceOut `shouldBe` "L2: beta line two with extra padding text\nL3: gamma TARGET_LEMMA line three padding"

      -- Case-insensitive grep_pattern served from memory across full file when toLine=0
      grepOut <- readSpilled store "stored:call_mem_1" 1 0 (Just "target_lemma")
      grepOut `shouldBe` "L3: gamma TARGET_LEMMA line three padding\nL5: epsilon target_lemma line five padding"

  it "readSpilled grep_pattern searches past preview cutoff, reports invalid regex errors cleanly, and caps output at scMaxReadChars" $
    withSystemTempDirectory "fisher-spill-grep" $ \root -> do
      let cfg = (defaultSpillConfig root "grep_sess")
            { scThresholdChars = 100
            , scPreviewChars = 80
            , scMaxReadChars = 200
            }
      store <- newSpillStore cfg
      let ls =
            [ if i == 45
                then "FOUND_DEEP_NEEDLE_45: theorem deep_fact : True := trivial"
                else "filler line " <> T.pack (show i) <> " with repeated match_many_token content"
            | i <- [1 .. 60 :: Int]
            ]
          body = T.intercalate "\n" ls
      (shown, mEntry) <- spillToolResult store "call_deep" "terminal" body
      mEntry `shouldSatisfy` (/= Nothing)
      -- Preview must NOT include line 45
      "FOUND_DEEP_NEEDLE_45" `T.isInfixOf` shown `shouldBe` False

      -- grep_pattern finds needle well past preview cutoff
      found <- readSpilled store "stored:call_deep" 1 0 (Just "found_deep_needle_45")
      found `shouldBe` "L45: FOUND_DEEP_NEEDLE_45: theorem deep_fact : True := trivial"

      -- Invalid regex reports clean error in both grepLines and readSpilled
      grepLines "[unclosed" ls `shouldSatisfy` isLeft
      badOut <- readSpilled store "stored:call_deep" 1 0 (Just "[unclosed")
      "Error:" `T.isPrefixOf` badOut `shouldBe` True
      "grep_pattern" `T.isInfixOf` badOut `shouldBe` True

      -- Many matches are capped at scMaxReadChars with omitted count
      capped <- readSpilled store "stored:call_deep" 1 0 (Just "match_many_token")
      T.length capped `shouldSatisfy` (<= scMaxReadChars cfg)
      "more matches omitted)" `T.isInfixOf` capped `shouldBe` True

  it "spillToolResult degrades gracefully to in-memory storage when disk write raises IOException" $
    withSystemTempDirectory "fisher-spill-ioerr" $ \root -> do
      let cfg = (defaultSpillConfig root "blocked_sess")
            { scWriteDisk = True
            , scThresholdChars = 50
            , scPreviewChars = 40
            , scMaxReadChars = 500
            }
      -- Place a regular file at scDir so createDirectoryIfMissing/atomicWriteWith fails with IOException
      createDirectoryIfMissing True (takeDirectory (scDir cfg))
      writeFile (scDir cfg) "not-a-directory"
      store <- newSpillStore cfg
      let body = T.intercalate "\n" ["line " <> T.pack (show i) <> " survives io error in memory" | i <- [1 .. 10 :: Int]]
      (shown, mEntry) <- spillToolResult store "call_ioerr" "terminal" body
      case mEntry of
        Nothing -> expectationFailure "expected in-memory spill entry on disk IOException"
        Just entry -> do
          sePath entry `shouldBe` Nothing
          seContent entry `shouldBe` body
      "[stored:stored:call_ioerr" `T.isInfixOf` shown `shouldBe` True
      -- readSpilled still serves slices and grep from memory
      sliced <- readSpilled store "stored:call_ioerr" 2 3 Nothing
      sliced `shouldBe` "L2: line 2 survives io error in memory\nL3: line 3 survives io error in memory"
      grepped <- readSpilled store "stored:call_ioerr" 1 0 (Just "line 9")
      grepped `shouldBe` "L9: line 9 survives io error in memory"
