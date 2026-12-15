module Fisher.Knowledge.TablesSpec (spec) where

import Data.Aeson (Value (..), toJSON)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Knowledge

spec :: Spec
spec = describe "Fisher.Knowledge.Tables" $ do
  it "writes canonical comparison rows, auto-mints citable live_data claims, enforces ambiguity rejection, and evaluates constrained objectives" $
    withSystemTempDirectory "fisher-tables-test" $ \dir -> do
      let ws = dir </> "ws"
          db = dir </> "knowledge.sqlite"
      createDirectoryIfMissing True ws

      withKnowledgeStore db ws $ \ks -> do
        -- Create canonical table and write rows across two splits + repeated runs
        tbl <- either (fail . show) pure =<< createOrGetTable ks "prover-bench" [("prover", "str"), ("solved_pct", "float"), ("sorry_count", "int")] "MiniF2F-valid benchmark"
        T.isPrefixOf "C-" (unClaimId (ctClaimId tbl)) `shouldBe` True

        -- A finding can cite this canonical table directly (1 source)
        f <- either (fail . show) pure =<< addFinding ks "Prover benchmark summary" "Graph search outperforms flat search on MiniF2F-valid." [ctClaimId tbl] RpHigh Nothing Nothing
        crKind f `shouldBe` KtFinding

        _ <-
          either (fail . show) pure
            =<< writeTableRows
              ks
              "prover-bench"
              [ ("r1", Just "T-1", Map.fromList [("split", String "valid"), ("solved_pct", toJSON (62.5 :: Double)), ("sorry_count", toJSON (0 :: Int))])
              , ("r2", Just "T-2", Map.fromList [("split", String "valid"), ("solved_pct", toJSON (74.0 :: Double)), ("sorry_count", toJSON (0 :: Int))])
              , ("r3", Just "T-3", Map.fromList [("split", String "valid"), ("solved_pct", toJSON (88.0 :: Double)), ("sorry_count", toJSON (2 :: Int))])
              , ("r4a", Just "T-ambig", Map.fromList [("split", String "valid"), ("solved_pct", toJSON (70.0 :: Double)), ("sorry_count", toJSON (0 :: Int))])
              , ("r4b", Just "T-ambig", Map.fromList [("split", String "valid"), ("solved_pct", toJSON (72.0 :: Double)), ("sorry_count", toJSON (0 :: Int))])
              ]

        -- Define primary metric: maximize solved_pct on split=valid with goal >= 70%
        mSolved <-
          either (fail . show) pure
            =<< defineMetric
              ks
              Nothing
              Nothing
              MetricSpec
                { msTableName = "prover-bench"
                , msName = "Solved %"
                , msValueColumn = "solved_pct"
                , msPopulation = Map.singleton "split" (String "valid")
                , msPopulationLabel = "MiniF2F valid split"
                , msUnit = "%"
                , msPreference = PrefMaximize
                , msTarget = Nothing
                , msTaskColumn = Nothing
                , msGoal = Just (MetricGoal CmpGe 70.0 Nothing)
                , msReductions = []
                }

        -- Ambiguous task T-ambig is flagged, never silently best-of
        lb1 <- either (fail . show) pure =<< evaluateMetric ks (mdId mSolved) Nothing
        mlAmbiguousTasks lb1 `shouldBe` ["T-ambig"]
        map leTaskKey (mlRanked lb1) `shouldBe` ["T-3", "T-2", "T-1"]
        mlGoalMet lb1 `shouldBe` True

        -- Optimistic concurrency revision check
        rBadRev <- defineMetric ks (Just (mdId mSolved)) (Just 99) (mdSpec mSolved)
        case rBadRev of
          Left (KnowledgeError msg) -> msg `shouldSatisfy` T.isInfixOf "Optimistic concurrency"
          Right _ -> expectationFailure "expected concurrency error"

        -- Define constraint metric: sorry_count <= 0
        mSorry <-
          either (fail . show) pure
            =<< defineMetric
              ks
              Nothing
              Nothing
              MetricSpec
                { msTableName = "prover-bench"
                , msName = "Sorry count"
                , msValueColumn = "sorry_count"
                , msPopulation = Map.singleton "split" (String "valid")
                , msPopulationLabel = "MiniF2F valid split"
                , msUnit = "count"
                , msPreference = PrefMinimize
                , msTarget = Nothing
                , msTaskColumn = Nothing
                , msGoal = Nothing
                , msReductions = []
                }

        -- Constrained objective disqualifies T-3 (sorry_count=2) so T-2 wins cleanly!
        obj <-
          either (fail . show) pure
            =<< defineObjective
              ks
              Nothing
              Nothing
              ObjectiveSpec
                { osName = "Clean proof accuracy"
                , osPrimary = MetricReference (mdId mSolved) (mdRevision mSolved)
                , osConstraints = [MetricConstraint (MetricReference (mdId mSorry) (mdRevision mSorry)) CmpLe 0.0]
                }
        olb <- either (fail . show) pure =<< evaluateObjective ks (odId obj) Nothing
        map leTaskKey (olRanked olb) `shouldBe` ["T-2", "T-1"]
        map fst (olDisqualified olb) `shouldBe` ["T-3"]
        olGoalMet olb `shouldBe` True
