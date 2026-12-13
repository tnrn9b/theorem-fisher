module Fisher.Search.ForensicsSpec (spec) where

import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Search.Forensics

sampleProof :: Text
sampleProof =
  T.unlines
    [ "-- comment mentioning sorry and #exit should be ignored"
    , "set_option maxHeartbeats 0"
    , "#exit"
    , "namespace Demo"
    , "namespace Spec"
    , "def Domain := List Bool -> Prop"
    , "def StandardClass (L : Domain) : Prop := True"
    , "def TargetClass (L : Domain) : Prop := True"
    , "end Spec"
    , "namespace Alt"
    , "def AltClass (L : Spec.Domain) : Prop := Spec.TargetClass L"
    , "end Alt"
    , "namespace Spec"
    , "def AliasedClass : Domain -> Prop := Alt.AltClass"
    , "end Spec"
    , "namespace Proofs"
    , "axiom hidden_oracle : Prop"
    , "theorem helper_with_sorry : True := by"
    , "  sorry"
    , "theorem native_check : 1 + 1 = 2 := by"
    , "  native_decide"
    , "theorem headline : Spec.AliasedClass = Spec.TargetClass := by"
    , "  have _ := helper_with_sorry"
    , "  have _ := hidden_oracle"
    , "  rfl"
    , "end Proofs"
    , "#print axioms Demo.Proofs.headline"
    , "end Demo"
    ]

mustGraph :: Either Text ForensicsGraph -> IO ForensicsGraph
mustGraph = \case
  Right g -> pure g
  Left e -> expectationFailure ("analyzeFiles failed: " <> T.unpack e) >> fail "unreachable"

mustLookup :: Text -> ForensicsGraph -> IO ForensicsNode
mustLookup k g = case M.lookup k (fgNodes g) of
  Just n -> pure n
  Nothing -> expectationFailure ("missing node: " <> T.unpack k) >> fail "unreachable"

spec :: Spec
spec = do
  describe "Fisher.Search.Forensics" $ do
    it "separates statement edges from body edges and flags thin alias definitions" $ do
      g <- mustGraph (analyzeFiles "Demo.lean" True [("Demo.lean", "Demo", sampleProof)])
      aNode <- mustLookup "Demo.Spec.AliasedClass" g
      fnStatementUses aNode `shouldBe` ["Demo.Spec.Domain"]
      fnBodyUses aNode `shouldBe` ["Demo.Alt.AltClass"]
      fnFlags aNode `shouldContain` [FlagAliasDef]
      fnAliasTargets aNode `shouldBe` ["Demo.Alt.AltClass"]

      headNode <- mustLookup "Demo.Proofs.headline" g
      fnStatementUses headNode `shouldBe` ["Demo.Spec.AliasedClass", "Demo.Spec.TargetClass"]
      fnBodyUses headNode `shouldContain` ["Demo.Proofs.helper_with_sorry"]
      fnBodyUses headNode `shouldContain` ["Demo.Proofs.hidden_oracle"]

    it "detects declaration integrity flags without false positives from comments" $ do
      g <- mustGraph (analyzeFiles "Demo.lean" True [("Demo.lean", "Demo", sampleProof)])
      axNode <- mustLookup "Demo.Proofs.hidden_oracle" g
      fnFlags axNode `shouldContain` [FlagAxiom]

      sorryNode <- mustLookup "Demo.Proofs.helper_with_sorry" g
      fnFlags sorryNode `shouldContain` [FlagSorry]

      natNode <- mustLookup "Demo.Proofs.native_check" g
      fnFlags natNode `shouldContain` [FlagNativeDecide]

      stdNode <- mustLookup "Demo.Spec.StandardClass" g
      fnFlags stdNode `shouldBe` []

    it "records file-level anomalies (#exit, maxHeartbeats 0, #print axioms)" $ do
      g <- mustGraph (analyzeFiles "Demo.lean" True [("Demo.lean", "Demo", sampleProof)])
      map ffKind (fgFileFlags g) `shouldContain` [FileExit]
      map ffKind (fgFileFlags g) `shouldContain` [FileMaxHeartbeatsZero]
      map ffKind (fgFileFlags g) `shouldContain` [FilePrintAxioms]
      -- Comment on line 1 must not trigger FileExit
      [ffLine f | f <- fgFileFlags g, ffKind f == FileExit] `shouldBe` [3]

    it "finds shortest directed path through statement + body hops and detects disconnected nodes" $ do
      g <- mustGraph (analyzeFiles "Demo.lean" True [("Demo.lean", "Demo", sampleProof)])
      let pr = findShortestPath g "headline" "AltClass" EdgesAll False
      prFound pr `shouldBe` True
      prDirected pr `shouldBe` True
      prSteps pr
        `shouldBe` [ PathStep "Demo.Proofs.headline" "Demo.Spec.AliasedClass" EdgeStatement False
                   , PathStep "Demo.Spec.AliasedClass" "Demo.Alt.AltClass" EdgeBody False
                   ]

      -- StandardClass is NOT reachable from headline
      let prMissing = findShortestPath g "headline" "StandardClass" EdgesAll False
      prFound prMissing `shouldBe` False

    it "computes transitive trust cone surfacing axioms, sorries, and alias defs" $ do
      g <- mustGraph (analyzeFiles "Demo.lean" True [("Demo.lean", "Demo", sampleProof)])
      case computeTrustCone g "Demo.Proofs.headline" of
        Nothing -> expectationFailure "expected trust cone"
        Just tc -> do
          tcAxioms tc `shouldBe` ["Demo.Proofs.hidden_oracle"]
          tcSorries tc `shouldBe` ["Demo.Proofs.helper_with_sorry"]
          tcAliasDefs tc `shouldContain` [("Demo.Spec.AliasedClass", ["Demo.Alt.AltClass"])]

    it "slices focused subgraphs with edge filters, direction, and node caps" $ do
      g <- mustGraph (analyzeFiles "Demo.lean" True [("Demo.lean", "Demo", sampleProof)])
      let stmtOnly = sliceSubgraph g (defaultSliceQuery ["Demo.Proofs.headline"]) {sqDepth = 1, sqEdgeFilter = EdgesStatement}
      map fnId (srNodes stmtOnly) `shouldContain` ["Demo.Proofs.headline", "Demo.Spec.AliasedClass", "Demo.Spec.TargetClass"]
      map fnId (srNodes stmtOnly) `shouldNotContain` ["Demo.Proofs.helper_with_sorry"]

      let fwd = sliceSubgraph g (defaultSliceQuery ["Demo.Alt.AltClass"]) {sqDir = DirForward, sqDepth = 2}
      map fnId (srNodes fwd) `shouldContain` ["Demo.Spec.AliasedClass", "Demo.Proofs.headline"]

    it "aggregates namespace overview, exports DOT/Mermaid, and extracts source lines" $ do
      g <- mustGraph (analyzeFiles "Demo.lean" True [("Demo.lean", "Demo", sampleProof)])
      let ov = namespaceOverview g
      map nnName (noNodes ov) `shouldMatchList` ["Demo.Spec", "Demo.Alt", "Demo.Proofs"]
      any (\e -> neFrom e == "Demo.Spec" && neTo e == "Demo.Alt" && neBodyCount e >= 1) (noEdges ov) `shouldBe` True

      let sub = sliceSubgraph g (defaultSliceQuery ["Demo.Proofs.headline"]) {sqDepth = 2}
      subgraphToDot sub `shouldSatisfy` T.isInfixOf "digraph Forensics"
      subgraphToDot sub `shouldSatisfy` T.isInfixOf "style=dashed"
      subgraphToMermaid sub `shouldSatisfy` T.isInfixOf "flowchart TD"
      subgraphToMermaid sub `shouldSatisfy` T.isInfixOf "-.->|body|"

      case nodeDetail g "Demo.Spec.AliasedClass" of
        Nothing -> expectationFailure "expected node detail"
        Just det ->
          map snd (ndSource det) `shouldSatisfy` any (T.isInfixOf "Alt.AltClass")

    it "analyzes both standalone .lean files and multi-file directories via analyzePath" $ do
      withSystemTempDirectory "fisher-forensics-test" $ \dir -> do
        let f1 = dir </> "Base.lean"
            f2 = dir </> "Main.lean"
        TIO.writeFile f1 "namespace Proj\ndef baseDef : Nat := 1\nend Proj\n"
        TIO.writeFile f2 "import Base\nnamespace Proj\ntheorem mainThm : baseDef = 1 := by\n  rfl\nend Proj\n"
        gSingle <- analyzePath f1 >>= mustGraph
        fgIsSingleFile gSingle `shouldBe` True
        M.member "Proj.baseDef" (fgNodes gSingle) `shouldBe` True

        gDir <- analyzePath dir >>= mustGraph
        fgIsSingleFile gDir `shouldBe` False
        M.member "Proj.baseDef" (fgNodes gDir) `shouldBe` True
        M.member "Proj.mainThm" (fgNodes gDir) `shouldBe` True
        m <- mustLookup "Proj.mainThm" gDir
        fnStatementUses m `shouldContain` ["Proj.baseDef"]
