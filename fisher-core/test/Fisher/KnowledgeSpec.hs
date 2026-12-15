module Fisher.KnowledgeSpec (spec) where

import Data.Aeson (object, (.=))
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Knowledge

spec :: Spec
spec = describe "Fisher.Knowledge" $ do
  it "captures verbatim file spans with exact line numbers and rejects fabricated, ambiguous, or escaping paths" $
    withSystemTempDirectory "fisher-kg-file" $ \dir -> do
      let ws = dir </> "ws"
          db = dir </> "knowledge.sqlite"
      createDirectoryIfMissing True (ws </> "results")
      TIO.writeFile
        (ws </> "results" </> "metrics.txt")
        "run_1: accuracy = 0.87\nrun_2: accuracy = 0.91\nstatus: ok\nstatus: ok\n"

      withKnowledgeStore db ws $ \ks -> do
        -- Exact unique span succeeds with accurate line range
        r1 <-
          captureFileEvidence
            ks
            "Run 2 holdout accuracy"
            [FileSpanInput "results/metrics.txt" "run_2: accuracy = 0.91" Nothing]
            RpHigh
            (Just "T-abc")
            Nothing
        c1 <- either (fail . show) pure r1
        T.isPrefixOf "C-" (unClaimId (crId c1)) `shouldBe` True
        crKind c1 `shouldBe` KtEvidence
        crPriority c1 `shouldBe` RpHigh
        crSources c1 `shouldBe` [CsFileSpan "results/metrics.txt" "run_2: accuracy = 0.91" (Just 2) (Just 2) Nothing]

        -- Fabricated quote is rejected
        rBad <-
          captureFileEvidence
            ks
            "Fabricated score"
            [FileSpanInput "results/metrics.txt" "run_2: accuracy = 0.99" Nothing]
            RpLow
            Nothing
            Nothing
        case rBad of
          Left (KnowledgeError msg) -> msg `shouldSatisfy` T.isInfixOf "not found verbatim"
          Right _ -> expectationFailure "expected fabricated quote to be rejected"

        -- Ambiguous repeated quote is rejected
        rDup <-
          captureFileEvidence
            ks
            "Repeated line"
            [FileSpanInput "results/metrics.txt" "status: ok" Nothing]
            RpLow
            Nothing
            Nothing
        case rDup of
          Left (KnowledgeError msg) -> msg `shouldSatisfy` T.isInfixOf "matched 2 times"
          Right _ -> expectationFailure "expected ambiguous quote to be rejected"

        -- Path traversal is rejected
        rEsc <-
          captureFileEvidence
            ks
            "Path escape"
            [FileSpanInput "../outside.txt" "anything" Nothing]
            RpLow
            Nothing
            Nothing
        case rEsc of
          Left (KnowledgeError msg) -> msg `shouldSatisfy` T.isInfixOf "workspace-relative"
          Right _ -> expectationFailure "expected path traversal to be rejected"

  it "captures figures and revises them in place while preserving claim ID and revision history" $
    withSystemTempDirectory "fisher-kg-fig" $ \dir -> do
      let ws = dir </> "ws"
          db = dir </> "knowledge.sqlite"
      createDirectoryIfMissing True ws
      writeFile (ws </> "plot.svg") "<svg>v1</svg>"

      withKnowledgeStore db ws $ \ks -> do
        c1 <- either (fail . show) pure =<< captureFigureFile ks "Loss curve v1" "plot.svg" (Just "Initial plot") RpMedium Nothing Nothing Nothing
        crKind c1 `shouldBe` KtFigure
        crRevision c1 `shouldBe` 1

        writeFile (ws </> "plot.svg") "<svg>v2-polished</svg>"
        c2 <- either (fail . show) pure =<< captureFigureFile ks "Loss curve v2" "plot.svg" (Just "Polished plot") RpHigh (Just (crId c1)) Nothing Nothing
        crId c2 `shouldBe` crId c1
        crRevision c2 `shouldBe` 2
        crTitle c2 `shouldBe` "Loss curve v2"

        revs <- getClaimRevisions ks (crId c1)
        length revs `shouldBe` 1
        rvRevision (head revs) `shouldBe` 1
        rvTitle (head revs) `shouldBe` "Loss curve v1"

  it "enforces finding provenance rules, supports formal_proof claims, append-only updates, related links, and dual-mode queries" $
    withSystemTempDirectory "fisher-kg-findings" $ \dir -> do
      let ws = dir </> "ws"
          db = dir </> "knowledge.sqlite"
      createDirectoryIfMissing True ws
      TIO.writeFile (ws </> "exp.log") "baseline rmse = 0.42\nregularized rmse = 0.31\n"
      TIO.writeFile (ws </> "Main.lean") "theorem main_thm : True := trivial\n"

      withKnowledgeStore db ws $ \ks -> do
        e1 <- either (fail . show) pure =<< captureFileEvidence ks "Baseline RMSE" [FileSpanInput "exp.log" "baseline rmse = 0.42" Nothing] RpLow Nothing Nothing
        e2 <- either (fail . show) pure =<< captureFileEvidence ks "Regularized RMSE" [FileSpanInput "exp.log" "regularized rmse = 0.31" Nothing] RpLow Nothing Nothing

        -- Finding with only 1 plain evidence claim is rejected
        rSingle <- addFinding ks "Weak claim" "Regularization helps." [crId e1] RpMedium Nothing Nothing
        case rSingle of
          Left (KnowledgeError msg) -> msg `shouldSatisfy` T.isInfixOf "at least 2 distinct"
          Right _ -> expectationFailure "expected single plain-evidence finding to be rejected"

        -- Finding with 2 distinct claims succeeds
        f1 <- either (fail . show) pure =<< addFinding ks "Regularization improves RMSE" "Regularization reduced holdout RMSE from 0.42 to 0.31." [crId e1, crId e2] RpHigh Nothing Nothing
        crKind f1 `shouldBe` KtFinding
        length (crSources f1) `shouldBe` 2

        -- Formal proof claim allows a 1-source finding backed by the canonical formal proof
        fp <-
          either (fail . show) pure
            =<< captureFormalProof
              ks
              "Lean proof of main_thm"
              FormalProofInput
                { fpiProver = "lean4"
                , fpiDeclaration = "main_thm"
                , fpiFilePath = "Main.lean"
                , fpiAxioms = []
                , fpiSorryCount = 0
                , fpiFlags = []
                , fpiSummary = "Verified main_thm cleanly with 0 sorries and 0 axioms."
                }
              RpHigh
              Nothing
              Nothing
        crKind fp `shouldBe` KtFormalProof

        f2 <- either (fail . show) pure =<< addFinding ks "Main theorem verified" "main_thm is completely proved without sorries or custom axioms." [crId fp] RpHigh Nothing Nothing
        crKind f2 `shouldBe` KtFinding

        -- Runtime live_data table also qualifies as a single canonical source
        tbl <- either (fail . show) pure =<< captureRuntimeEvidence ks KtLiveData "Model comparison table" "3 rows comparing RF/GBM/MLP" "model-comparison" (object ["rows" .= (3 :: Int)]) RpMedium Nothing Nothing
        f3 <- either (fail . show) pure =<< addFinding ks "Comparison summary" "GBM leads the comparison table." [crId tbl] RpMedium Nothing Nothing
        crKind f3 `shouldBe` KtFinding

        -- Update finding appends new sources without removing old ones and adds related links
        f1' <- either (fail . show) pure =<< updateFinding ks (crId f1) Nothing (Just "Regularization consistently reduced RMSE.") Nothing [crId tbl] [crId f2]
        crRevision f1' `shouldBe` 2
        length (crSources f1') `shouldBe` 3
        crRelated f1' `shouldBe` [crId f2]

        -- Reject combining query with structural filters
        badQ <- queryClaims ks defaultClaimQuery {cqQuery = Just "RMSE", cqKind = Just KtFinding}
        case badQ of
          Left (KnowledgeError msg) -> msg `shouldSatisfy` T.isInfixOf "cannot be combined"
          Right _ -> expectationFailure "expected dual-mode conflict error"

        -- Relevance search ranks RMSE finding at top
        qRes <- either (fail . show) pure =<< queryClaims ks defaultClaimQuery {cqQuery = Just "regularization RMSE"}
        map crId (qrClaims qRes) `shouldSatisfy` elem (crId f1)

        -- Degree=1 expansion from f1 pulls in its sources and related findings
        degRes <- either (fail . show) pure =<< queryClaims ks defaultClaimQuery {cqClaimIds = Just [crId f1], cqDegree = 1}
        let expandedIds = map crId (qrClaims degRes)
        expandedIds `shouldMatchList` [crId f1, crId e1, crId e2, crId tbl, crId f2]

        -- Graph snapshot counts and edges
        snap <- graphSnapshot ks
        Map.lookup "finding" (kgsCountByKind snap) `shouldBe` Just 3
        Map.lookup "formal_proof" (kgsCountByKind snap) `shouldBe` Just 1
        any (\e -> keKind e == "supports" && keFrom e == crId e1 && keTo e == crId f1) (kgsEdges snap) `shouldBe` True
        any (\e -> keKind e == "related") (kgsEdges snap) `shouldBe` True

        -- Deleting an unreferenced finding succeeds
        deleteFinding ks (crId f3) False `shouldReturn` Right True
        getClaimById ks (crId f3) `shouldReturn` Nothing
