module Fisher.Search.DualRetrievalSpec (spec) where

import Data.Aeson (ToJSON (..), Value (..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as M
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V
import Test.Hspec

import Fisher.Search.DualRetrieval
import Fisher.Search.Index

mkEntry :: Text -> Kind -> Text -> FilePath -> Int -> Text -> [Text] -> Bool -> Entry
mkEntry name kind stmt file line modName uses priv =
  Entry
    { eName = name
    , eKind = kind
    , eStatement = stmt
    , eFile = file
    , eLine = line
    , eModule = modName
    , eUses = uses
    , ePrivate = priv
    }

mkIndex :: [(Text, [Text])] -> [Entry] -> Index
mkIndex imports entries =
  Index
    { ixEntries = entries
    , ixImports = M.fromList imports
    , ixByName = M.fromListWith (\_ old -> old) (zip (map entryKey entries) [0 ..])
    }

hitNames :: RetrievalResponse -> [Text]
hitNames = map (eName . rhEntry) . rrHits

spec :: Spec
spec = do
  describe "Fisher.Search.DualRetrieval" $ do
    it "parseRetrievalQuery enforces strict mutual exclusivity between query and exact filters, validates max_hops in {0, 1, -1}, and rejects empty requests" $ do
      parseRetrievalQuery (object ["query" .= ("monotone counter" :: Text)])
        `shouldBe` Right (QuerySemantic (defaultSemanticSpec "monotone counter"))

      parseRetrievalQuery (object ["query" .= ("monotone" :: Text), "limit" .= (5 :: Int), "min_ratio" .= (0.5 :: Double)])
        `shouldBe` Right (QuerySemantic (SemanticSpec "monotone" 5 0.5))

      parseRetrievalQuery
        ( object
            [ "ids" .= (["A.foo"] :: [Text])
            , "regex" .= ("bar.*" :: Text)
            , "kind" .= (["theorem", "lemma"] :: [Text])
            , "module" .= ("Proj" :: Text)
            , "owner" .= ("Proj/Basic.lean" :: Text)
            , "max_hops" .= (1 :: Int)
            , "limit" .= (15 :: Int)
            ]
        )
        `shouldBe` Right
          ( QueryExact
              ExactSpec
                { esIds = ["A.foo"]
                , esRegex = Just "bar.*"
                , esKinds = [KTheorem, KLemma]
                , esModule = Just "Proj"
                , esOwner = Just "Proj/Basic.lean"
                , esMaxHops = HopsOne
                , esLimit = 15
                }
          )

      parseRetrievalQuery (object ["kind" .= ("def" :: Text), "max_hops" .= (0 :: Int)])
        `shouldBe` Right (QueryExact (defaultExactSpec {esKinds = [KDef], esMaxHops = HopsZero}))

      parseRetrievalQuery (object ["module" .= ("Proj" :: Text), "max_hops" .= (-1 :: Int)])
        `shouldBe` Right (QueryExact (defaultExactSpec {esModule = Just "Proj", esMaxHops = HopsUnlimited}))

      let mutexErr =
            Left
              "Mutual exclusivity error: 'query' (semantic recall) cannot be combined with exact filters (ids, regex, kind, module, owner, max_hops). Issue separate calls."
      parseRetrievalQuery (object ["query" .= ("foo" :: Text), "ids" .= (["x"] :: [Text])]) `shouldBe` mutexErr
      parseRetrievalQuery (object ["query" .= ("foo" :: Text), "regex" .= ("x" :: Text)]) `shouldBe` mutexErr
      parseRetrievalQuery (object ["query" .= ("foo" :: Text), "kind" .= ("theorem" :: Text)]) `shouldBe` mutexErr
      parseRetrievalQuery (object ["query" .= ("foo" :: Text), "module" .= ("Proj" :: Text)]) `shouldBe` mutexErr
      parseRetrievalQuery (object ["query" .= ("foo" :: Text), "owner" .= ("Proj/" :: Text)]) `shouldBe` mutexErr
      parseRetrievalQuery (object ["query" .= ("foo" :: Text), "max_hops" .= (1 :: Int)]) `shouldBe` mutexErr

      parseRetrievalQuery (object ["ids" .= (["x"] :: [Text]), "max_hops" .= (2 :: Int)]) `shouldSatisfy` isLeft
      parseRetrievalQuery (object ["ids" .= (["x"] :: [Text]), "max_hops" .= (-2 :: Int)]) `shouldSatisfy` isLeft

      parseRetrievalQuery (object []) `shouldSatisfy` isLeft
      parseRetrievalQuery (object ["query" .= ("" :: Text)]) `shouldSatisfy` isLeft
      parseRetrievalQuery (object ["query" .= ("   " :: Text)]) `shouldSatisfy` isLeft
      parseRetrievalQuery (object ["ids" .= ([] :: [Text])]) `shouldSatisfy` isLeft
      parseRetrievalQuery (object ["max_hops" .= (1 :: Int)]) `shouldSatisfy` isLeft
      parseRetrievalQuery Null `shouldSatisfy` isLeft

    it "runDualRetrieval exact mode applies ids/regex/kind/module/owner filters with file visibility and expands eUses via cycle-safe BFS for max_hops 0, 1, and -1 with asymmetric verbosity" $ do
      let bSecretKey = privateKey "B" "B.secret_b"
          ix =
            mkIndex
              [ ("A", ["B", "B.Sub", "Bar"])
              , ("B", ["C"])
              , ("B.Sub", ["C"])
              , ("Bar", [])
              , ("C", [])
              , ("D", [])
              ]
              [ mkEntry "A.priv_above" KLemma "private lemma A.priv_above : True :=" "A.lean" 5 "A" [] True
              , mkEntry "A.at_goal" KTheorem "theorem A.at_goal : True :=" "A.lean" 20 "A" [] False
              , mkEntry "A.below_goal" KTheorem "theorem A.below_goal : True :=" "A.lean" 25 "A" [] False
              , mkEntry "B.secret_b" KLemma "private lemma B.secret_b : True :=" "B.lean" 5 "B" [] True
              , mkEntry "B.b1" KTheorem "theorem B.b1 : Nat.succ 0 = 1 :=" "B.lean" 10 "B" ["B.b2", "C.c1", bSecretKey] False
              , mkEntry "B.b2" KDef "def B.b2 : Nat := 1" "B.lean" 15 "B" ["B.b1", "C.c2"] False
              , mkEntry "B.Sub.helper" KAbbrev "abbrev B.Sub.helper : Nat := 2" "B/Sub.lean" 3 "B.Sub" [] False
              , mkEntry "Bar.unrelated" KTheorem "theorem Bar.unrelated : True :=" "Bar.lean" 3 "Bar" [] False
              , mkEntry "C.c1" KLemma "lemma C.c1 : 1 = 1 :=" "C.lean" 4 "C" ["C.c2", "B.b1"] False
              , mkEntry "C.c2" KAxiom "axiom C.c2 : Nat" "C.lean" 8 "C" ["C.c1"] False
              , mkEntry "D.unimported" KTheorem "theorem D.unimported : True :=" "D.lean" 1 "D" [] False
              ]

      -- max_hops = 0: direct hit only
      let q0 = QueryExact (defaultExactSpec {esIds = ["B.b1"], esMaxHops = HopsZero})
      case runDualRetrieval ix "A.lean" 20 q0 of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> do
          rrMode resp `shouldBe` "exact"
          rrExhaustive resp `shouldBe` True
          rrNotice resp `shouldBe` Nothing
          hitNames resp `shouldBe` ["B.b1"]
          map rhVerbosity (rrHits resp) `shouldBe` [FullDirect]

      -- max_hops = 1: direct + 1-hop visible neighbors (private B.secret_b excluded!)
      let q1 = QueryExact (defaultExactSpec {esIds = ["B.b1"], esMaxHops = HopsOne})
      case runDualRetrieval ix "A.lean" 20 q1 of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> do
          hitNames resp `shouldBe` ["B.b1", "C.c1", "B.b2"]
          map rhVerbosity (rrHits resp) `shouldBe` [FullDirect, CompactNeighbor 1, CompactNeighbor 1]
          let rendered = renderDualRetrieval 2000 resp
          rendered `shouldSatisfy` T.isInfixOf "theorem B.b1 : Nat.succ 0 = 1 :="
          rendered `shouldSatisfy` T.isInfixOf "[hop 1] lemma C.c1 (C)"
          rendered `shouldSatisfy` T.isInfixOf "[hop 1] def B.b2 (B)"
          rendered `shouldSatisfy` (not . T.isInfixOf "def B.b2 : Nat := 1")
          rendered `shouldSatisfy` (not . T.isInfixOf "B.secret_b")

      -- max_hops = -1: transitive cycle-safe closure
      let qInf = QueryExact (defaultExactSpec {esIds = ["B.b1"], esMaxHops = HopsUnlimited})
      case runDualRetrieval ix "A.lean" 20 qInf of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> do
          hitNames resp `shouldBe` ["B.b1", "C.c1", "B.b2", "C.c2"]
          map rhVerbosity (rrHits resp)
            `shouldBe` [FullDirect, CompactNeighbor 1, CompactNeighbor 1, CompactNeighbor 2]

      -- Visibility: private in own file above goal is visible; at/below goal is not; unimported D is not
      let qPriv = QueryExact (defaultExactSpec {esKinds = [KLemma, KTheorem]})
      case runDualRetrieval ix "A.lean" 20 qPriv of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> do
          let ns = hitNames resp
          ns `shouldSatisfy` elem "A.priv_above"
          ns `shouldSatisfy` notElem "A.at_goal"
          ns `shouldSatisfy` notElem "A.below_goal"
          ns `shouldSatisfy` notElem "B.secret_b"
          ns `shouldSatisfy` notElem "D.unimported"

      -- Module prefix filter: "B" matches "B" and "B.Sub", not "Bar"
      let qMod = QueryExact (defaultExactSpec {esModule = Just "B"})
      case runDualRetrieval ix "A.lean" 20 qMod of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> do
          hitNames resp `shouldSatisfy` elem "B.b1"
          hitNames resp `shouldSatisfy` elem "B.Sub.helper"
          hitNames resp `shouldSatisfy` notElem "Bar.unrelated"

      -- Owner filter by file path and namespace prefix
      let qOwnerFile = QueryExact (defaultExactSpec {esOwner = Just "C.lean"})
      case runDualRetrieval ix "A.lean" 20 qOwnerFile of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> hitNames resp `shouldBe` ["C.c1", "C.c2"]

      let qOwnerNs = QueryExact (defaultExactSpec {esOwner = Just "B.Sub"})
      case runDualRetrieval ix "A.lean" 20 qOwnerNs of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> hitNames resp `shouldBe` ["B.Sub.helper"]

      -- Regex filter + invalid regex error
      let qRegex = QueryExact (defaultExactSpec {esRegex = Just "Nat\\.succ"})
      case runDualRetrieval ix "A.lean" 20 qRegex of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> hitNames resp `shouldBe` ["B.b1"]

      runDualRetrieval ix "A.lean" 20 (QueryExact (defaultExactSpec {esRegex = Just "[unclosed"}))
        `shouldSatisfy` isLeft

      -- Compact neighbor line <= 120 chars even with long name/module, and maxChars cap respected
      let longName = "LongNamespace." <> T.replicate 140 "x"
          longIx =
            mkIndex
              [("A", [])]
              [ mkEntry "A.seed" KTheorem "theorem A.seed : True :=" "A.lean" 1 "A" [longName] False
              , mkEntry longName KDef ("def " <> longName <> " : Nat := 0") "A.lean" 2 "A" [] False
              ]
      case runDualRetrieval longIx "A.lean" 10 (QueryExact (defaultExactSpec {esIds = ["A.seed"], esMaxHops = HopsOne})) of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> do
          let rendered = renderDualRetrieval 5000 resp
              hopLines = filter (T.isPrefixOf "[hop 1]") (T.lines rendered)
          length hopLines `shouldBe` 1
          map T.length hopLines `shouldSatisfy` all (<= 120)
          T.length (renderDualRetrieval 40 resp) `shouldSatisfy` (<= 40)

    it "runDualRetrieval semantic mode labels results non-exhaustive and separates static ImportancePrior so a high-relevance PriorLow entry outranks a low-relevance PriorHigh entry" $ do
      classifyPrior (mkEntry "t" KTheorem "" "A.lean" 1 "A" [] False) `shouldBe` PriorHigh
      classifyPrior (mkEntry "l" KLemma "" "A.lean" 1 "A" [] False) `shouldBe` PriorHigh
      classifyPrior (mkEntry "d" KDef "" "A.lean" 1 "A" [] False) `shouldBe` PriorMedium
      classifyPrior (mkEntry "a" KAbbrev "" "A.lean" 1 "A" [] False) `shouldBe` PriorMedium
      classifyPrior (mkEntry "s" KStructure "" "A.lean" 1 "A" [] False) `shouldBe` PriorMedium
      classifyPrior (mkEntry "c" KClass "" "A.lean" 1 "A" [] False) `shouldBe` PriorMedium
      classifyPrior (mkEntry "i" KInductive "" "A.lean" 1 "A" [] False) `shouldBe` PriorMedium
      classifyPrior (mkEntry "n" KInstance "" "A.lean" 1 "A" [] False) `shouldBe` PriorLow
      classifyPrior (mkEntry "x" KAxiom "" "A.lean" 1 "A" [] False) `shouldBe` PriorLow
      classifyPrior (mkEntry "o" KOpaque "" "A.lean" 1 "A" [] False) `shouldBe` PriorLow

      let ix =
            mkIndex
              [("A", [])]
              [ mkEntry "low_relevance_thm" KTheorem "theorem low_relevance_thm : alpha = alpha :=" "A.lean" 1 "A" [] False
              , mkEntry "high_relevance_axiom" KAxiom "axiom high_relevance_axiom : alpha * beta * gamma = gamma" "A.lean" 2 "A" [] False
              , mkEntry "noise_1" KDef "def noise_1 : alpha := 1" "A.lean" 3 "A" [] False
              , mkEntry "noise_2" KDef "def noise_2 : alpha := 2" "A.lean" 4 "A" [] False
              , mkEntry "tie_axiom" KAxiom "axiom tie_axiom : zeta = zeta" "A.lean" 5 "A" [] False
              , mkEntry "tie_theorem" KTheorem "theorem tie_theorem : zeta = zeta" "A.lean" 6 "A" [] False
              ]

      let semQ = QuerySemantic (SemanticSpec "alpha beta gamma" 10 0.1)
      case runDualRetrieval ix "A.lean" 50 semQ of
        Left err -> expectationFailure (T.unpack err)
        Right resp -> do
          rrMode resp `shouldBe` "semantic"
          rrExhaustive resp `shouldBe` False
          rrNotice resp
            `shouldBe` Just
              "Semantic recall results are non-exhaustive leads; use exact filters (ids/regex/module/kind) for complete verification."
          take 2 (hitNames resp) `shouldBe` ["high_relevance_axiom", "low_relevance_thm"]
          map rhPrior (take 2 (rrHits resp)) `shouldBe` [PriorLow, PriorHigh]
          let rendered = renderDualRetrieval 2000 resp
          rendered `shouldSatisfy` T.isPrefixOf "Semantic recall results are non-exhaustive leads"
          case toJSON resp of
            Object km -> do
              KM.lookup "exhaustive" km `shouldBe` Just (Bool False)
              KM.lookup "mode" km `shouldBe` Just (String "semantic")
              case KM.lookup "hits" km of
                Just (Array arr) -> V.length arr `shouldSatisfy` (>= 2)
                other -> expectationFailure ("expected hits array, got " <> show other)
            other -> expectationFailure ("expected JSON object, got " <> show other)

      -- Tie-breaking within 1e-9: identical BM25 scores -> PriorHigh beats PriorLow
      let tieIx =
            mkIndex
              [("A", [])]
              [ mkEntry "item_axiom" KAxiom "axiom : unique_tie_token = unique_tie_token" "A.lean" 1 "A" [] False
              , mkEntry "item_theorem" KTheorem "theorem : unique_tie_token = unique_tie_token" "A.lean" 2 "A" [] False
              ]
      case runDualRetrieval tieIx "A.lean" 10 (QuerySemantic (defaultSemanticSpec "unique_tie_token")) of
        Left err -> expectationFailure (T.unpack err)
        Right resp ->
          hitNames resp `shouldBe` ["item_theorem", "item_axiom"]
      where
        isLeft = \case
          Left _ -> True
          Right _ -> False
