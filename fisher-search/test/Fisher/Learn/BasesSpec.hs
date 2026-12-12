module Fisher.Learn.BasesSpec (spec) where

import Data.Aeson (object, (.=))
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.List (sort)
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing, doesDirectoryExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.LLM.Embed (BehaviorEncoder (..), EmbedConfig (..), defaultEmbedConfig, formatBehaviorInput)
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http (HttpResp (..), Transport (..))
import Fisher.LLM.Types (HttpReq (..))
import Fisher.Learn.Bases
import Fisher.Learn.Drift (TurnInput (..), classifySpeechActs, evalContractPreds)
import Fisher.Learn.Mistakes (ToolCall (..))
import Fisher.Py.Value (PyVal (..))
import Fisher.Role (Role (..), roleName)
import Fisher.Role.Contract (defaultContract, lingViolation)
import Fisher.Role.Subspace (RoleBases (..))
import Fisher.Sha256 (sha256Hex)

mockEmbedTransport :: (Text -> [Double]) -> IO (Transport, IORef [Text])
mockEmbedTransport vecFor = do
  seenRef <- newIORef []
  let tr =
        Transport
          { tRequest = \req _ -> do
              let inputs = case hrBody req of
                    Just (PDict kvs) -> case lookup "input" kvs of
                      Just (PList xs) -> [s | PStr s <- xs]
                      _ -> []
                    _ -> []
              modifyIORef' seenRef (<> inputs)
              let items =
                    [ object ["index" .= idx, "embedding" .= vecFor txt]
                    | (idx, txt) <- zip [0 :: Int ..] inputs
                    ]
                  body = BL.toStrict (A.encode (object ["data" .= items]))
              pure (Right (HttpResp 200 [("content-type", "application/json")] body))
          , tStream = \_ _ _ -> pure (Left ConnectionError)
          }
  pure (tr, seenRef)

lookupRoleVec :: Map.Map Text Role -> Text -> [Double]
lookupRoleVec textToRole txt =
  let roleIdx = maybe 0 fromEnum (Map.lookup txt textToRole)
      -- 16-dimensional space: 2 orthogonal coordinates per role (indices 2*r, 2*r+1)
      -- so every role lies in a distinct 2D orthogonal subspace.
      c0 = 2 * roleIdx
      c1 = 2 * roleIdx + 1
      phase = fromIntegral (T.length txt `mod` 7 + 1)
   in [ if i == c0
          then 1.0
          else if i == c1 then phase * 0.1 else 0.0
      | i <- [0 .. 15]
      ]

spec :: Spec
spec = describe "Fisher.Learn.Bases" $ do
  it "defaultSeedBytes parses cleanly and provides >= 16 demos for every Role" $ do
    case parseSeedYaml defaultSeedBytes of
      Left err -> expectationFailure ("expected defaultSeedBytes to parse, got: " <> T.unpack err)
      Right sf -> do
        sfVersion sf `shouldBe` 1
        let allRoles = [minBound .. maxBound] :: [Role]
        sort (Map.keys (sfRoles sf)) `shouldBe` sort allRoles
        mapM_
          ( \r -> case Map.lookup r (sfRoles sf) of
              Nothing -> expectationFailure ("missing role " <> T.unpack (roleName r))
              Just rs -> do
                T.strip (rsDescription rs) `shouldSatisfy` (not . T.null)
                length (rsDemos rs) `shouldSatisfy` (>= 16)
                let formatted =
                      formatBehaviorInput "" "" (rsDescription rs)
                        : [formatBehaviorInput (sdContext d) (sdHistory d) (sdOutput d) | d <- rsDemos rs]
                all (not . T.isPrefixOf "ROLE:") formatted `shouldBe` True
          )
          allRoles

  it "defaultSeedBytes demos satisfy each role's symbolic contract and allowed speech acts" $ do
    sf <- either (fail . T.unpack) pure (parseSeedYaml defaultSeedBytes)
    mapM_
      ( \(r, rs) -> do
          let contract = defaultContract r
          mapM_
            ( \(idx, d) -> do
                let ti =
                      TurnInput
                        { tiRole = r
                        , tiTimestamp = 1.0
                        , tiSeq = idx
                        , tiContext = sdContext d
                        , tiHistory = sdHistory d
                        , tiOutput = sdOutput d
                        , tiToolCalls =
                            [ ToolCall 0 "lean_diagnostic_messages" Nothing Nothing
                            | r == Helper && not ("Declining" `T.isPrefixOf` sdOutput d)
                            ]
                        , tiOutcomeClass = ""
                        , tiOutcomeText = ""
                        , tiGoal = ""
                        , tiAccepted = Nothing
                        , tiProblem = Nothing
                        , tiIsFinal = True
                        , tiAttemptToolCalls = Nothing
                        }
                    violations = evalContractPreds contract ti
                    dLing = lingViolation contract (classifySpeechActs ti)
                (r, idx, violations) `shouldBe` (r, idx, [])
                (r, idx, dLing) `shouldBe` (r, idx, 0.0)
            )
            (zip [1 :: Int ..] (rsDemos rs))
      )
      (Map.toList (sfRoles sf))

  it "parseSeedYaml accepts both object entries and plain string shorthand, and rejects unknown role keys" $ do
    let goodYaml =
          TE.encodeUtf8 $
            T.unlines
              [ "version: 1"
              , "roles:"
              , "  worker:"
              , "    description: \"Closes an assigned Lean goal.\""
              , "    demos:"
              , "      - context: \"Goal: a = a\""
              , "        history: \"Checked lean_goal.\""
              , "        output: \"Closed with rfl.\\nNOTE: Done.\""
              , "      - output: \"Output-only object entry.\""
              , "      - \"Plain string shorthand demo.\""
              ]
    case parseSeedYaml goodYaml of
      Left err -> expectationFailure ("unexpected parse error: " <> T.unpack err)
      Right sf -> do
        sfVersion sf `shouldBe` 1
        case Map.lookup Worker (sfRoles sf) of
          Nothing -> expectationFailure "expected worker role"
          Just rs -> do
            rsDescription rs `shouldBe` "Closes an assigned Lean goal."
            rsDemos rs
              `shouldBe` [ SeedDemo "Goal: a = a" "Checked lean_goal." "Closed with rfl.\nNOTE: Done."
                         , SeedDemo "" "" "Output-only object entry."
                         , SeedDemo "" "" "Plain string shorthand demo."
                         ]

    let unknownRoleYaml =
          TE.encodeUtf8 $
            T.unlines
              [ "version: 1"
              , "roles:"
              , "  bogus_role:"
              , "    description: \"Invalid.\""
              , "    demos:"
              , "      - \"Something\""
              ]
    parseSeedYaml unknownRoleYaml `shouldSatisfy` either (T.isInfixOf "bogus_role") (const False)

    let badVersionYaml =
          TE.encodeUtf8 $
            T.unlines
              [ "version: 99"
              , "roles:"
              , "  worker:"
              , "    description: \"Desc\""
              , "    demos:"
              , "      - \"Demo\""
              ]
    parseSeedYaml badVersionYaml `shouldSatisfy` either (const True) (const False)

    let emptyOutputYaml =
          TE.encodeUtf8 $
            T.unlines
              [ "version: 1"
              , "roles:"
              , "  worker:"
              , "    description: \"Desc\""
              , "    demos:"
              , "      - context: \"ctx\""
              , "        output: \"   \""
              ]
    parseSeedYaml emptyOutputYaml `shouldSatisfy` either (const True) (const False)

  it "buildAndSaveBases returns Left on NoEncoder without writing files" $
    withSystemTempDirectory "bases-noenc" $ \home -> do
      res <- buildAndSaveBases home 4 0.5 NoEncoder defaultSeedBytes
      res `shouldBe` Left "no embedding encoder configured (set fisher.drift.embedding.url in config.yaml)"
      dirExists <- doesDirectoryExist (roleBasesDir home)
      dirExists `shouldBe` False

  it "buildAndSaveBases embeds descriptions and demos with role-free formatBehaviorInput, writes JSON, and loads back" $
    withSystemTempDirectory "bases-build" $ \home -> do
      sf <- either (fail . T.unpack) pure (parseSeedYaml defaultSeedBytes)
      let textToRole =
            Map.fromList
              [ (txt, r)
              | (r, rs) <- Map.toList (sfRoles sf)
              , txt <-
                  formatBehaviorInput "" "" (rsDescription rs)
                    : [formatBehaviorInput (sdContext d) (sdHistory d) (sdOutput d) | d <- rsDemos rs]
              ]
      (tr, seenRef) <- mockEmbedTransport (lookupRoleVec textToRole)
      let cfg =
            defaultEmbedConfig
              { ecUrl = "https://embed.example/v1/embeddings"
              , ecModel = "BAAI/bge-small-en-v1.5"
              , ecBatchSize = 24
              }
          enc = HttpEncoder cfg tr Nothing (const (pure Nothing))
      res <- buildAndSaveBases home 4 0.5 enc defaultSeedBytes
      report <- either (fail . T.unpack) pure res

      seen <- readIORef seenRef
      length seen `shouldBe` Map.size textToRole
      all (not . T.isPrefixOf "ROLE:") seen `shouldBe` True
      all (not . T.isInfixOf "ROLE:") seen `shouldBe` True

      brModel report `shouldBe` "BAAI/bge-small-en-v1.5"
      brDim report `shouldBe` 16
      brPath report `shouldBe` roleBasesPath home "BAAI/bge-small-en-v1.5"
      brWarnings report `shouldBe` []
      let allRoles = [minBound .. maxBound] :: [Role]
      sort (Map.keys (brRanks report)) `shouldBe` sort allRoles
      all (>= 1) (Map.elems (brRanks report)) `shouldBe` True

      loaded <- loadBasesForModel home "BAAI/bge-small-en-v1.5"
      case loaded of
        Left err -> expectationFailure ("loadBasesForModel failed: " <> T.unpack err)
        Right Nothing -> expectationFailure "expected Just RoleBases"
        Right (Just rb) -> do
          rbVersion rb `shouldBe` 1
          rbModel rb `shouldBe` "BAAI/bge-small-en-v1.5"
          rbDim rb `shouldBe` 16
          rbSeedSha256 rb `shouldBe` sha256Hex defaultSeedBytes
          Map.map (length . rsDemos) (sfRoles sf) `shouldBe` rbDemoCounts rb

      missing <- loadBasesForModel home "other/model"
      missing `shouldBe` Right Nothing

      installed <- listInstalledBases home
      length installed `shouldBe` 1
      case installed of
        [(p, Right rb)] -> do
          p `shouldBe` brPath report
          rbModel rb `shouldBe` "BAAI/bge-small-en-v1.5"
        other -> expectationFailure ("unexpected listInstalledBases result: " <> show other)

  it "buildAndSaveBases emits overlap warning when two roles produce identical embeddings" $
    withSystemTempDirectory "bases-overlap" $ \home -> do
      let twoRoleYaml =
            TE.encodeUtf8 $
              T.unlines
                [ "version: 1"
                , "roles:"
                , "  worker:"
                , "    description: \"Worker description\""
                , "    demos:"
                , "      - \"Worker demo 1\""
                , "      - \"Worker demo 2\""
                , "  planner:"
                , "    description: \"Planner description\""
                , "    demos:"
                , "      - \"Planner demo 1\""
                , "      - \"Planner demo 2\""
                ]
      (tr, _) <- mockEmbedTransport (const [1.0, 0.0, 0.0, 0.0])
      let cfg = defaultEmbedConfig {ecUrl = "https://embed.example/v1/embeddings", ecModel = "test-overlap"}
          enc = HttpEncoder cfg tr Nothing (const (pure Nothing))
      res <- buildAndSaveBases home 4 0.5 enc twoRoleYaml
      report <- either (fail . T.unpack) pure res
      brWarnings report `shouldSatisfy` (not . null)
      let joined = T.unlines (brWarnings report)
      joined `shouldSatisfy` T.isInfixOf "worker"
      joined `shouldSatisfy` T.isInfixOf "planner"

  it "listInstalledBases handles missing directories, ignores non-json files, and surfaces corrupt JSON errors" $
    withSystemTempDirectory "bases-list" $ \home -> do
      emptyList <- listInstalledBases home
      emptyList `shouldBe` []

      let dir = roleBasesDir home
      createDirectoryIfMissing True dir
      writeFile (dir </> "README.txt") "ignore me"
      writeFile (dir </> "corrupt.json") "{not valid json"

      entries <- listInstalledBases home
      case entries of
        [(p, Left _)] -> p `shouldBe` (dir </> "corrupt.json")
        other -> expectationFailure ("expected single corrupt entry, got: " <> show other)
