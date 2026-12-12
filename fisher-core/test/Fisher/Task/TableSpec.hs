{-# LANGUAGE DataKinds #-}

module Fisher.Task.TableSpec (spec) where

import Data.Aeson (Result (..), Value (..), eitherDecode, encode, fromJSON, object, toJSON, (.=))
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy (..))
import qualified Data.Text as T
import Test.Hspec

import Fisher.Role (Role (..), partText)
import Fisher.Task.Table
import Fisher.Task.Table.Internal (mkRuntimeStamp)
import Fisher.Task.Types (TaskId (..))

coord :: Proxy 'Coordinator
coord = Proxy

baseSchema :: TableSchema
baseSchema =
  TableSchema
    { tsName = "proof_results"
    , tsColumns =
        [ ("goal", ColText)
        , ("attempts", ColInt)
        , ("dollars", ColDouble)
        , ("proved", ColBool)
        , ("meta", ColJson)
        ]
    , tsProtocol = "Kernel-verified Lean 4 lemma graph results"
    }

spec :: Spec
spec = do
  describe "Fisher.Task.Table" $ do
    it "defineTable rejects empty name, empty column, and duplicate column names" $ do
      defineTable coord baseSchema {tsName = ""} `shouldBe` Left ErrEmptyTableName
      defineTable coord baseSchema {tsName = "   "} `shouldBe` Left ErrEmptyTableName
      defineTable coord baseSchema {tsColumns = [("", ColText)]} `shouldBe` Left ErrEmptyColumnName
      defineTable coord baseSchema {tsColumns = [("goal", ColText), ("  ", ColInt)]} `shouldBe` Left ErrEmptyColumnName
      defineTable coord baseSchema {tsColumns = [("goal", ColText), ("goal", ColInt)]}
        `shouldBe` Left (ErrDuplicateColumn "goal")
      case defineTable coord baseSchema of
        Left err -> expectationFailure ("unexpected error: " <> show err)
        Right tbl -> do
          rtSchema tbl `shouldBe` baseSchema
          rtRows tbl `shouldBe` Map.empty

    it "recordRuntimeRow validates column types, rejects unknown columns and NaN/Infinity doubles without mutating table, and upserts by TaskId" $ do
      tbl0 <- either (fail . show) pure (defineTable coord baseSchema)
      let stamp1 = mkRuntimeStamp "graph-runtime"
          stamp2 = mkRuntimeStamp "engine-runtime"
          row1 =
            Map.fromList
              [ ("goal", VText "thm1")
              , ("attempts", VInt 2)
              , ("dollars", VDouble 0.125)
              , ("proved", VBool True)
              , ("meta", VJson (object ["tactic" .= ("simp" :: T.Text)]))
              ]
      tbl1 <- either (fail . show) pure (recordRuntimeRow stamp1 10.0 (TaskId "T-1") row1 tbl0)
      Map.lookup (TaskId "T-1") (rtRows tbl1)
        `shouldBe` Just
          TableRow
            { trRowId = TaskId "T-1"
            , trCells = row1
            , trUpdatedAt = 10.0
            , trSource = "graph-runtime"
            }

      -- Reject unknown column without mutating table
      let badUnknown = recordRuntimeRow stamp1 11.0 (TaskId "T-1") (Map.singleton "bogus" (VText "x")) tbl1
      badUnknown `shouldBe` Left (ErrUnknownColumn "bogus")
      Map.size (rtRows tbl1) `shouldBe` 1
      (Map.lookup (TaskId "T-1") (rtRows tbl1) >>= Map.lookup "bogus" . trCells) `shouldBe` Nothing

      -- Reject type mismatch without mutating table
      let badType = recordRuntimeRow stamp1 11.0 (TaskId "T-1") (Map.singleton "attempts" (VText "two")) tbl1
      badType `shouldBe` Left (ErrTypeMismatch "attempts" ColInt (VText "two"))

      -- Reject NaN, +Infinity, -Infinity in VDouble without mutating table
      case recordRuntimeRow stamp1 11.0 (TaskId "T-1") (Map.singleton "dollars" (VDouble (0 / 0))) tbl1 of
        Left (ErrNonFiniteDouble col d) -> do
          col `shouldBe` "dollars"
          isNaN d `shouldBe` True
        other -> expectationFailure ("expected ErrNonFiniteDouble for NaN, got: " <> show other)

      case recordRuntimeRow stamp1 11.0 (TaskId "T-1") (Map.singleton "dollars" (VDouble (1 / 0))) tbl1 of
        Left (ErrNonFiniteDouble col d) -> do
          col `shouldBe` "dollars"
          isInfinite d `shouldBe` True
        other -> expectationFailure ("expected ErrNonFiniteDouble for +Infinity, got: " <> show other)

      case recordRuntimeRow stamp1 11.0 (TaskId "T-1") (Map.singleton "dollars" (VDouble ((-1) / 0))) tbl1 of
        Left (ErrNonFiniteDouble col d) -> do
          col `shouldBe` "dollars"
          isInfinite d `shouldBe` True
        other -> expectationFailure ("expected ErrNonFiniteDouble for -Infinity, got: " <> show other)

      -- VNull is allowed for any column type
      tbl2 <-
        either
          (fail . show)
          pure
          (recordRuntimeRow stamp2 12.0 (TaskId "T-2") (Map.fromList [("goal", VText "thm2"), ("meta", VNull)]) tbl1)
      Map.size (rtRows tbl2) `shouldBe` 2

      -- Upsert by TaskId merges cells, updates timestamp and source
      tbl3 <-
        either
          (fail . show)
          pure
          (recordRuntimeRow stamp2 15.0 (TaskId "T-1") (Map.singleton "attempts" (VInt 3)) tbl2)
      case Map.lookup (TaskId "T-1") (rtRows tbl3) of
        Nothing -> expectationFailure "missing upserted row T-1"
        Just r -> do
          trUpdatedAt r `shouldBe` 15.0
          trSource r `shouldBe` "engine-runtime"
          Map.lookup "attempts" (trCells r) `shouldBe` Just (VInt 3)
          Map.lookup "goal" (trCells r) `shouldBe` Just (VText "thm1")

    it "citeRow formats table:<name>#<task_id>" $ do
      citeRow "proof_results" (TaskId "T-1") `shouldBe` "table:proof_results#T-1"
      citeRow "eval" (TaskId "N-42") `shouldBe` "table:eval#N-42"

    it "renderTablePrompt renders structured PromptPart and truncates cleanly within maxChars keeping header" $ do
      let schema =
            TableSchema
              { tsName = "results"
              , tsColumns = [("goal", ColText), ("status", ColText)]
              , tsProtocol = "test protocol"
              }
          stamp = mkRuntimeStamp "test"
      tbl0 <- either (fail . show) pure (defineTable coord schema)
      tbl1 <- either (fail . show) pure (recordRuntimeRow stamp 1.0 (TaskId "T-1") (Map.fromList [("goal", VText "oldest_lemma"), ("status", VText "proved")]) tbl0)
      tbl2 <- either (fail . show) pure (recordRuntimeRow stamp 2.0 (TaskId "T-2") (Map.fromList [("goal", VText "errored_lemma"), ("status", VText "error: timeout")]) tbl1)
      tbl3 <- either (fail . show) pure (recordRuntimeRow stamp 3.0 (TaskId "T-3") (Map.fromList [("goal", VText "middle_lemma"), ("status", VText "proved")]) tbl2)
      tbl4 <- either (fail . show) pure (recordRuntimeRow stamp 4.0 (TaskId "T-4") (Map.fromList [("goal", VText "newest_lemma"), ("status", VText "proved")]) tbl3)

      let fullTxt = partText (renderTablePrompt 5000 tbl4)
      fullTxt `shouldSatisfy` T.isPrefixOf "# Table: results\n| row_id | goal | status |\n| --- | --- | --- |"
      fullTxt `shouldSatisfy` T.isInfixOf "T-1"
      fullTxt `shouldSatisfy` T.isInfixOf "T-4"
      fullTxt `shouldSatisfy` (not . T.isInfixOf "rows omitted")

      let budget = 175
          truncTxt = partText (renderTablePrompt budget tbl4)
      T.length truncTxt `shouldSatisfy` (<= budget)
      truncTxt `shouldSatisfy` T.isPrefixOf "# Table: results\n| row_id | goal | status |\n| --- | --- | --- |"
      truncTxt `shouldSatisfy` T.isInfixOf "rows omitted)"
      -- Errored row T-2 and newest row T-4 should be prioritized over oldest T-1
      truncTxt `shouldSatisfy` T.isInfixOf "T-2"
      truncTxt `shouldSatisfy` (not . T.isInfixOf "T-1")

      -- Budget smaller than header preserves full header without truncating it
      let headerOnly = "# Table: results\n| row_id | goal | status |\n| --- | --- | --- |"
      partText (renderTablePrompt 10 tbl4) `shouldBe` headerOnly

      -- Pipe and newline characters in cell values are escaped cleanly
      tblEsc <-
        either (fail . show) pure $
          recordRuntimeRow
            stamp
            5.0
            (TaskId "T-5")
            (Map.fromList [("goal", VText "a | b\nc"), ("status", VText "ok\r\ndone")])
            tbl0
      let escTxt = partText (renderTablePrompt 5000 tblEsc)
      escTxt `shouldSatisfy` T.isInfixOf "| T-5 | a \\| b c | ok  done |"

    it "ResultTable JSON round-trip preserves all CellVal constructors" $ do
      tbl0 <- either (fail . show) pure (defineTable coord baseSchema)
      let stamp = mkRuntimeStamp "json-test"
          cells1 =
            Map.fromList
              [ ("goal", VText "thm_all")
              , ("attempts", VInt 7)
              , ("dollars", VDouble 42.0)
              , ("proved", VBool False)
              , ("meta", VJson (object ["k" .= ("v" :: T.Text), "n" .= (1 :: Int)]))
              ]
          cells2 =
            Map.fromList
              [ ("goal", VNull)
              , ("attempts", VNull)
              , ("dollars", VDouble 0.5)
              , ("proved", VBool True)
              , ("meta", VJson Null)
              ]
      tbl1 <- either (fail . show) pure (recordRuntimeRow stamp 1.5 (TaskId "T-1") cells1 tbl0)
      tbl2 <- either (fail . show) pure (recordRuntimeRow stamp 2.5 (TaskId "T-2") cells2 tbl1)

      eitherDecode (encode tbl2) `shouldBe` Right tbl2
      fromJSON (toJSON tbl2) `shouldBe` Success tbl2
