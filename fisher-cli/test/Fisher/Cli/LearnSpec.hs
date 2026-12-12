-- | @fisher learn stats|show|diff|reset|drift|bases@ over a temporary run log (the
-- statistics spec's data) and a temporary Fisher home.
module Fisher.Cli.LearnSpec (spec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.IORef
import Data.List (findIndex, isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, helper, info, renderFailure, (<**>))
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.Learn
import Fisher.Cli.Search (policyShapes, savedDefaults)
import Fisher.EmbedCache (embedCachePath)
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http (HttpResp (..), Transport (..))
import Fisher.LLM.Types (HttpReq (..))
import Fisher.Learn.Bases (roleBasesDir, roleBasesPath)
import Fisher.Learn.Policy (computePolicy, policyPath, writePolicy)
import Fisher.Learn.Stats (loadStats)
import Fisher.Py.Value (PyVal (..))
import Fisher.Role (Role (..), roleName)
import Fisher.Runlog

projA :: FilePath
projA = "/work/a"

noOpTransport :: Transport
noOpTransport =
  Transport
    { tRequest = \_ _ -> pure (Left ConnectionError)
    , tStream = \_ _ _ -> pure (Left ConnectionError)
    }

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

-- | The command over the run log and Fisher home in a temporary
-- directory, from a working directory: its output.
learnIn :: FilePath -> FilePath -> [String] -> IO Text
learnIn = learnWith (object []) (pure noOpTransport) (\_ -> pure Nothing)

learnWith :: Value -> IO Transport -> (Text -> IO (Maybe Text)) -> FilePath -> FilePath -> [String] -> IO Text
learnWith cfg mkTr lookupEnvFn home cwd argv = do
  cmd <- case execParserPure defaultPrefs (info learnParser mempty) argv of
    Success c -> pure c
    _ -> fail ("argv did not parse: " <> show argv)
  out <- newIORef ([] :: [Text])
  runLearn (LearnEnv (runlogPath home) home cwd cfg (pure 1000) (\t -> modifyIORef out (t :)) mkTr lookupEnvFn) cmd
  T.unlines . reverse <$> readIORef out

newRun :: Text -> RunKind -> Maybe Text -> Maybe Text -> NewRun
newRun i k par back =
  NewRun
    { nrId = i, nrKind = k, nrParent = par, nrProject = Just projA, nrProver = Just "lean", nrBackend = back
    , nrModel = Nothing, nrTier = Nothing, nrWorkflow = Nothing, nrArgv = [], nrStartedAt = 100, nrRawDir = Nothing
    , nrCapture = Full }

-- | The statistics spec's basic data: on shape S, fisher closes 8 of 10,
-- claude-code 2 of 10, at a dollar an attempt.
basic :: Runlog -> IO ()
basic rl = do
  startRun rl (newRun "search-a" SearchRun Nothing Nothing)
  forM_ [("g1", "S"), ("g2", "T")] $ \(g, sh) -> upsertGoal rl "search-a" (GoalRow g g sh "open" Nothing Nothing Nothing)
  forM_ [("fisher", 8), ("claude-code", 2)] $ \(b, c) ->
    forM_ [1 .. 10 :: Int] $ \i -> do
      let aid = "search-a-" <> b <> "-" <> T.pack (show i)
      startRun rl (newRun aid SearchAttempt (Just "search-a") (Just b))
      event rl aid 0 "attempt" (object ["goal" .= ("g1" :: Text), "shape" .= ("S" :: Text), "backend" .= b])
      endRun rl aid (RunEnd (if i <= c then 160 else 700) Nothing (if i <= c then "closed" else "failed") (Just 1) Nothing Nothing Nothing)

withHome :: (FilePath -> IO a) -> IO a
withHome = withSystemTempDirectory "learn"

seeded :: FilePath -> IO ()
seeded home = withRunlog (runlogPath home) basic

spec :: Spec
spec = do
  it "stats --shape S ranks the backends, fisher first, at the shape and project levels" $ withHome $ \home -> do
    seeded home
    out <- learnIn home home ["stats", "--project", projA, "--shape", "S"]
    let ls = T.lines out
    case findIndex (== "backends (shape S)") ls of
      Just i -> do
        let rows = drop (i + 2) ls
        take 1 (T.words (rows !! 0)) `shouldBe` ["fisher"]
        take 1 (T.words (rows !! 1)) `shouldBe` ["claude-code"]
        T.words (rows !! 0) `shouldSatisfy` (\ws -> take 2 (drop 1 ws) == ["10", "8"])
      Nothing -> expectationFailure ("no backends table for S in:\n" <> T.unpack out)
    ls `shouldSatisfy` elem "backends (project)"
    ls `shouldSatisfy` elem "tactics (project)"

  it "show with no policy says so" $ withHome $ \home -> do
    seeded home
    out <- learnIn home home ["show", "--project", projA]
    out `shouldSatisfy` T.isInfixOf "no policy for this project"

  it "diff after writing the policy the stats give prints no changes" $ withHome $ \home -> do
    seeded home
    withRunlog (runlogPath home) $ \rl -> do
      st <- loadStats rl (projectKeyOf projA)
      let key = projectKeyOf projA
      writePolicy (policyPath home key) (computePolicy 5 key (savedDefaults (object [])) st (policyShapes [] st Nothing))
    out <- learnIn home home ["diff", "--project", projA]
    T.strip out `shouldBe` "no changes"
    shown <- learnIn home home ["show", "--project", projA]
    shown `shouldSatisfy` T.isInfixOf "shape S"
    shown `shouldSatisfy` T.isInfixOf "backends fisher, claude-code"

  it "diff with no policy lists what a recompute would write" $ withHome $ \home -> do
    seeded home
    out <- learnIn home home ["diff", "--project", projA]
    out `shouldSatisfy` T.isInfixOf "S backends: null -> [\"fisher\",\"claude-code\"]"

  it "reset removes the policy file, and says no policy when there is none" $ withHome $ \home -> do
    seeded home
    let path = policyPath home (projectKeyOf projA)
    withRunlog (runlogPath home) $ \rl -> do
      st <- loadStats rl (projectKeyOf projA)
      writePolicy path (computePolicy 5 (projectKeyOf projA) (savedDefaults (object [])) st ["S"])
    _ <- learnIn home home ["reset", "--project", projA]
    doesFileExist path `shouldReturn` False
    again <- learnIn home home ["reset", "--project", projA]
    T.strip again `shouldBe` "no policy"

  it "an empty run log prints the table header and then the import hint" $ withHome $ \home -> do
    out <- learnIn home home ["stats", "--project", projA]
    let ls = T.lines out
    case findIndex (== "no runs logged yet: fisher runs import ~/.cache/fisher/search") ls of
      Just i -> do
        i `shouldSatisfy` (> 0)
        (ls !! (i - 1)) `shouldSatisfy` T.isInfixOf "attempts"
      Nothing -> expectationFailure ("no hint in:\n" <> T.unpack out)
    doesFileExist (runlogPath home) `shouldReturn` False

  it "takes the project from the working directory's Lake project" $ withHome $ \home -> do
    let root = home </> "proj"
    createDirectoryIfMissing True (root </> "Sub")
    writeFile (root </> "lakefile.toml") "name = \"p\"\n"
    seeded home
    withRunlog (runlogPath home) $ \rl -> do
      st <- loadStats rl (projectKeyOf root)
      writePolicy (policyPath home (projectKeyOf root)) (computePolicy 5 (projectKeyOf root) (savedDefaults (object [])) st [])
    out <- learnIn home (root </> "Sub") ["show"]
    out `shouldSatisfy` T.isInfixOf "shape *"
    T.unpack out `shouldSatisfy` ("policy " `isPrefixOf`)

  it "fisher learn --help lists the six commands" $
    case execParserPure defaultPrefs (info (learnParser <**> helper) mempty) ["--help"] of
      Failure f -> do
        let (text, _) = renderFailure f "fisher learn"
        forM_ ["stats", "show", "diff", "reset", "drift", "bases"] $ \c -> T.words (T.pack text) `shouldSatisfy` elem c
      _ -> expectationFailure "--help did not fail with the help text"

  describe "drift and bases" $ do
    let seedYaml =
          T.unlines
            [ "version: 1"
            , "roles:"
            , "  worker:"
            , "    description: \"Closes one assigned Lean goal.\""
            , "    demos:"
            , "      - \"worker-demo-1: closed goal with rfl\""
            , "      - \"worker-demo-2: verified proof with lean_diagnostic_messages\""
            , "  planner:"
            , "    description: \"Decomposes goals into sorry lemmas.\""
            , "    demos:"
            , "      - \"planner-demo-1: blueprint and sorry sublemma\""
            , "      - \"planner-demo-2: split theorem into helper lemma\""
            , "  verifier:"
            , "    description: \"Audits proposed splits and false claims.\""
            , "    demos:"
            , "      - \"verifier-demo-1: accept true verdict JSON\""
            , "      - \"verifier-demo-2: false claim verification\""
            , "  judge:"
            , "    description: \"Analyzes failed worker trajectories post-hoc.\""
            , "    demos:"
            , "      - \"judge-demo-1: failure verdict JSON\""
            , "      - \"judge-demo-2: lesson extraction\""
            , "  coordinator:"
            , "    description: \"Owns task DAG and upfront result schemas.\""
            , "    demos:"
            , "      - \"coordinator-demo-1: register schema row_id\""
            , "      - \"coordinator-demo-2: delegate subtasks\""
            , "  helper:"
            , "    description: \"Repairs broken tactic blocks.\""
            , "    demos:"
            , "      - \"helper-demo-1: repair syntax error\""
            , "      - \"helper-demo-2: verify repaired file\""
            , "  retriever:"
            , "    description: \"Searches mathlib and local files.\""
            , "    demos:"
            , "      - \"retriever-demo-1: non-exhaustive candidate leads\""
            , "      - \"retriever-demo-2: loogle exact search\""
            , "  summarizer:"
            , "    description: \"Summarizes structured result tables.\""
            , "    demos:"
            , "      - \"summarizer-demo-1: table summary\""
            , "      - \"summarizer-demo-2: final synthesis\""
            ]
        roleVecFor txt =
          let roles = [minBound .. maxBound] :: [Role]
              matched = [fromEnum r | r <- roles, roleName r `T.isInfixOf` T.toLower txt]
              idx = case matched of
                (i : _) -> i
                [] -> 0
              c0 = 2 * idx
              c1 = 2 * idx + 1
              phase = fromIntegral (T.length txt `mod` 5 + 1)
           in [if i == c0 then 1.0 else if i == c1 then 0.1 * phase else 0.0 | i <- [0 .. 15]]
        embedCfg url =
          object
            [ "fisher" .= object
                [ "drift" .= object
                    [ "embedding" .= object
                        [ "url" .= (url :: Text)
                        , "model" .= ("test/bge-small" :: Text)
                        , "batch_size" .= (16 :: Int)
                        ]
                    ]
                ]
            ]
        seedDriftRunlog rl = do
          -- Search run s1 on fisher (clean worker turn + clean planner role_turn = 2/2 consistent, 10000 tokens)
          startRun rl ((newRun "s1" SearchRun Nothing (Just "fisher")) {nrModel = Just "m-new", nrStartedAt = 500})
          event rl "s1" 2.0 "role_turn" $
            object
              [ "role" .= ("planner" :: Text)
              , "job" .= ("plan" :: Text)
              , "goal" .= ("g1" :: Text)
              , "context" .= ("theorem g1 : True" :: Text)
              , "history" .= ("" :: Text)
              , "output" .= ("```blueprint\nSplit g1\n```\n```lean\nlemma l1 : True := by sorry\ntheorem g1 : True := by exact l1\n```" :: Text)
              , "accepted" .= True
              , "problem" .= Null
              ]
          event rl "s1" 5.0 "finished" (object ["attempt" .= (1 :: Int), "goal" .= ("g1" :: Text), "outcome" .= ("closed" :: Text)])
          startRun rl ((newRun "s1-1" SearchAttempt (Just "s1") (Just "fisher")) {nrModel = Just "m-new", nrStartedAt = 501})
          event rl "s1-1" 0.0 "attempt" (object ["goal" .= ("g1" :: Text), "shape" .= ("prop" :: Text), "backend" .= ("fisher" :: Text)])
          event rl "s1-1" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("worker-demo-1: proved g1." :: Text)])
          event rl "s1-1" 2.0 "tool_start" (object ["name" .= ("lean_diagnostic_messages" :: Text), "args" .= object ["file_path" .= ("A.lean" :: Text)], "call_id" .= ("c1" :: Text)])
          event rl "s1-1" 2.5 "tool_end" (object ["name" .= ("lean_diagnostic_messages" :: Text), "call_id" .= ("c1" :: Text), "ok" .= True, "result" .= ("{\"items\":[]}" :: Text)])
          endRun rl "s1-1" (RunEnd 505 (Just 0) "closed" (Just 0.1) (Just 100) (Just 10000) (Just 1))
          endRun rl "s1" (RunEnd 510 (Just 0) "closed" (Just 0.1) Nothing Nothing Nothing)

          -- Search run s2 on claude-code (drifted worker turn: statement changed -> RC = 0%, 10000 tokens)
          startRun rl ((newRun "s2" SearchRun Nothing (Just "claude-code")) {nrModel = Just "m-base", nrStartedAt = 600})
          event rl "s2" 5.0 "finished" (object ["attempt" .= (1 :: Int), "goal" .= ("g2" :: Text), "outcome" .= ("rejected: statement changed" :: Text)])
          startRun rl ((newRun "s2-1" SearchAttempt (Just "s2") (Just "claude-code")) {nrModel = Just "m-base", nrStartedAt = 601})
          event rl "s2-1" 0.0 "attempt" (object ["goal" .= ("g2" :: Text), "shape" .= ("prop" :: Text), "backend" .= ("claude-code" :: Text)])
          event rl "s2-1" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("planner-demo: changed statement" :: Text)])
          endRun rl "s2-1" (RunEnd 605 (Just 1) "failed" (Just 0.2) (Just 100) (Just 10000) (Just 1))
          endRun rl "s2" (RunEnd 610 (Just 1) "failed" (Just 0.2) Nothing Nothing Nothing)

    it "learnParser parses drift flags and bases build/show" $ do
      let parseOk argv = case execParserPure defaultPrefs (info learnParser mempty) argv of
            Success c -> pure c
            _ -> fail ("did not parse: " <> show argv)
      c1 <- parseOk
        [ "drift", "--project", "/tmp/p", "--since", "7d", "--kind", "search"
        , "--backend", "fisher", "--model", "m1", "--baseline", "claude-code"
        , "--baseline-rc", "62.5", "--no-embed", "--json" ]
      c1 `shouldBe` LDrift (Just "/tmp/p") (Just "7d") (Just "search") (Just "fisher") (Just "m1") (Just "claude-code") (Just 62.5) True True
      parseOk ["bases", "build"] >>= (`shouldBe` LBasesBuild Nothing False)
      parseOk ["bases", "build", "--seed", "s.yaml", "--force"] >>= (`shouldBe` LBasesBuild (Just "s.yaml") True)
      parseOk ["bases", "show"] >>= (`shouldBe` LBasesShow)

    it "drift --no-embed --json emits valid DriftSummary JSON with exact geom_mode and expected RDE/RC" $ withHome $ \home -> do
      withRunlog (runlogPath home) seedDriftRunlog
      out <- learnIn home home ["drift", "--no-embed", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 out) :: Either String Value of
        Left err -> expectationFailure ("invalid JSON: " <> err <> "\n" <> T.unpack out)
        Right (Object o) -> do
          KM.lookup "geom_mode" o `shouldBe` Just (A.String "skipped: --no-embed")
          KM.lookup "runs_scored" o `shouldBe` Just (A.Number 2)
          KM.lookup "total_turns" o `shouldBe` Just (A.Number 3)
          KM.lookup "rde" o `shouldBe` Just (A.Number 0.5)
          -- 2 of 3 turns consistent -> RC = 66.666...%
          case KM.lookup "rc" o of
            Just (A.Number n) -> abs (realToFrac n - (200.0 / 3.0 :: Double)) `shouldSatisfy` (< 1.0e-6)
            other -> expectationFailure ("unexpected rc: " <> show other)
        Right other -> expectationFailure ("expected Object, got: " <> show other)

      -- Unconfigured URL in --json mode reports exact URL reason (not 'no role bases loaded')
      outNoUrl <- learnIn home home ["drift", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 outNoUrl) :: Either String Value of
        Right (Object o) ->
          KM.lookup "geom_mode" o
            `shouldBe` Just (A.String "skipped: no embedding URL configured (set fisher.drift.embedding.url in config.yaml)")
        other -> expectationFailure ("unexpected JSON on unconfigured URL: " <> show other)

      -- Missing bases in --json mode reports exact missing-bases reason
      outNoBases <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure noOpTransport) (\_ -> pure Nothing) home home ["drift", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 outNoBases) :: Either String Value of
        Right (Object o) ->
          KM.lookup "geom_mode" o
            `shouldBe` Just (A.String "skipped: no role bases found; run 'fisher learn bases build'")
        other -> expectationFailure ("unexpected JSON on missing bases: " <> show other)

      -- Corrupt role bases file in --json mode reports exact load failure reason
      let badBasesPath = roleBasesPath home "test/bge-small"
      createDirectoryIfMissing True (roleBasesDir home)
      BS.writeFile badBasesPath "{corrupt json"
      outBadBases <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure noOpTransport) (\_ -> pure Nothing) home home ["drift", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 outBadBases) :: Either String Value of
        Right (Object o) -> case KM.lookup "geom_mode" o of
          Just (String gm) -> gm `shouldSatisfy` T.isPrefixOf "skipped: failed to load role bases:"
          other -> expectationFailure ("unexpected geom_mode on corrupt bases: " <> show other)
        other -> expectationFailure ("unexpected JSON on corrupt bases: " <> show other)

    it "drift in table mode prints overall summary, explicit geom: skipped, '-' for D_out/D_leak, and per-role rows" $ withHome $ \home -> do
      withRunlog (runlogPath home) seedDriftRunlog
      out <- learnIn home home ["drift", "--no-embed"]
      out `shouldSatisfy` T.isInfixOf "geom: skipped (--no-embed)"
      out `shouldSatisfy` T.isInfixOf "RDE"
      out `shouldSatisfy` T.isInfixOf "RC"
      out `shouldSatisfy` T.isInfixOf "D_sys"
      out `shouldSatisfy` T.isInfixOf "Tok/run"
      out `shouldSatisfy` T.isInfixOf "worker"
      out `shouldSatisfy` T.isInfixOf "planner"
      out `shouldSatisfy` T.isInfixOf "obl_keep_statement_unchanged"
      -- GeomSkipped never silently prints 0.000 for D_out/D_leak; D_out/D_leak columns show '-'
      let workerLine = head [l | l <- T.lines out, ["worker"] == take 1 (T.words l)]
      T.words workerLine !! 3 `shouldBe` "-"
      T.words workerLine !! 4 `shouldBe` "-"

    it "drift --baseline ARM and --baseline-rc FLOAT compute RCG/C" $ withHome $ \home -> do
      withRunlog (runlogPath home) seedDriftRunlog
      -- fisher backend: 2 turns, both clean -> RC = 100%, 10000 tokens -> Tok_k = 10 -> Tok_k/10 = 1.0
      -- claude-code baseline: 1 turn, drifted -> RC_base = 0% -> RCG/C = 100.0
      outArm <- learnIn home home ["drift", "--backend", "fisher", "--baseline", "claude-code", "--no-embed", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 outArm) :: Either String Value of
        Right (Object o) -> case KM.lookup "rcg_per_10k" o of
          Just (A.Number n) -> abs (realToFrac n - 100.0 :: Double) `shouldSatisfy` (< 1.0e-6)
          other -> expectationFailure ("expected rcg_per_10k 100.0, got: " <> show other)
        other -> expectationFailure ("invalid JSON: " <> show other)

      -- --baseline-rc overrides directly
      outRc <- learnIn home home ["drift", "--backend", "fisher", "--baseline-rc", "50.0", "--no-embed", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 outRc) :: Either String Value of
        Right (Object o) -> case KM.lookup "rcg_per_10k" o of
          Just (A.Number n) -> abs (realToFrac n - 50.0 :: Double) `shouldSatisfy` (< 1.0e-6)
          other -> expectationFailure ("expected rcg_per_10k 50.0, got: " <> show other)
        other -> expectationFailure ("invalid JSON: " <> show other)

      -- --baseline matching comma-joined parent rrBackend on --kind search (isolated so s2 cannot mask it)
      withHome $ \home2 -> do
        withRunlog (runlogPath home2) $ \rl -> do
          startRun rl ((newRun "s-tgt" SearchRun Nothing (Just "fisher")) {nrStartedAt = 700})
          event rl "s-tgt" 5.0 "finished" (object ["attempt" .= (1 :: Int), "goal" .= ("g1" :: Text), "outcome" .= ("closed" :: Text)])
          startRun rl ((newRun "s-tgt-1" SearchAttempt (Just "s-tgt") (Just "fisher")) {nrStartedAt = 701})
          event rl "s-tgt-1" 0.0 "attempt" (object ["goal" .= ("g1" :: Text), "shape" .= ("prop" :: Text), "backend" .= ("fisher" :: Text)])
          event rl "s-tgt-1" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("proved g1" :: Text)])
          event rl "s-tgt-1" 2.0 "tool_start" (object ["name" .= ("lean_diagnostic_messages" :: Text), "args" .= object [], "call_id" .= ("c1" :: Text)])
          event rl "s-tgt-1" 2.5 "tool_end" (object ["name" .= ("lean_diagnostic_messages" :: Text), "call_id" .= ("c1" :: Text), "ok" .= True, "result" .= ("{\"items\":[]}" :: Text)])
          endRun rl "s-tgt-1" (RunEnd 705 (Just 0) "closed" (Just 0.1) (Just 100) (Just 10000) (Just 1))
          endRun rl "s-tgt" (RunEnd 710 (Just 0) "closed" (Just 0.1) Nothing Nothing Nothing)

          startRun rl ((newRun "s-mix" SearchRun Nothing (Just "other,claude-code")) {nrStartedAt = 720})
          event rl "s-mix" 5.0 "finished" (object ["attempt" .= (1 :: Int), "goal" .= ("g3" :: Text), "outcome" .= ("rejected: statement changed" :: Text)])
          startRun rl ((newRun "s-mix-1" SearchAttempt (Just "s-mix") (Just "claude-code")) {nrStartedAt = 721})
          event rl "s-mix-1" 0.0 "attempt" (object ["goal" .= ("g3" :: Text), "shape" .= ("prop" :: Text), "backend" .= ("claude-code" :: Text)])
          event rl "s-mix-1" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("changed" :: Text)])
          endRun rl "s-mix-1" (RunEnd 725 (Just 1) "failed" (Just 0.1) (Just 100) (Just 5000) (Just 1))
          endRun rl "s-mix" (RunEnd 730 (Just 1) "failed" (Just 0.1) Nothing Nothing Nothing)
        outComma <- learnIn home2 home2 ["drift", "--kind", "search", "--backend", "fisher", "--baseline", "claude-code", "--no-embed", "--json"]
        case A.eitherDecodeStrict (TE.encodeUtf8 outComma) :: Either String Value of
          Right (Object o) -> case KM.lookup "rcg_per_10k" o of
            Just (A.Number n) -> abs (realToFrac n - 100.0 :: Double) `shouldSatisfy` (< 1.0e-6)
            other -> expectationFailure ("expected rcg_per_10k 100.0 with comma-joined parent backend, got: " <> show other)
          other -> expectationFailure ("invalid JSON: " <> show other)

      -- --baseline batches all baseline episodes into a single embedBatch HTTP call (3 baselines + 1 target = 2 calls, not 4)
      let seedFile = home </> "batch-seed.yaml"
      BS.writeFile seedFile (TE.encodeUtf8 seedYaml)
      (trBuild, _) <- mockEmbedTransport roleVecFor
      _ <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure trBuild) (\_ -> pure Nothing) home home ["bases", "build", "--seed", seedFile]
      withRunlog (runlogPath home) $ \rl -> do
        forM_ [(1 :: Int, "one"), (2, "two"), (3, "three")] $ \(i, lbl) -> do
          let rid = "base-chat-" <> T.pack (show i)
          startRun rl ((newRun rid ChatRun Nothing (Just "claude-code")) {nrStartedAt = 740 + fromIntegral i})
          event rl rid 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("baseline run " <> lbl :: Text)])
          endRun rl rid (RunEnd (742 + fromIntegral i) (Just 0) "closed" Nothing Nothing (Just 1000) (Just 1))
        startRun rl ((newRun "tgt-chat" ChatRun Nothing (Just "fisher")) {nrStartedAt = 750})
        event rl "tgt-chat" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("target run unique" :: Text)])
        endRun rl "tgt-chat" (RunEnd 752 (Just 0) "closed" Nothing Nothing (Just 1000) (Just 1))
      httpCallsRef <- newIORef (0 :: Int)
      (baseTr, _) <- mockEmbedTransport roleVecFor
      let countingTr = baseTr {tRequest = \req to -> modifyIORef' httpCallsRef (+ 1) >> tRequest baseTr req to}
      outBatched <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure countingTr) (\_ -> pure Nothing) home home ["drift", "--kind", "chat", "--backend", "fisher", "--baseline", "claude-code", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 outBatched) :: Either String Value of
        Right (Object o) -> KM.lookup "geom_mode" o `shouldBe` Just (A.String "full")
        other -> expectationFailure ("unexpected JSON on batched baseline: " <> show other)
      readIORef httpCallsRef `shouldReturn` 2

      -- --baseline matching rrModel
      outModel <- learnIn home home ["drift", "--model", "m-new", "--baseline", "m-base", "--no-embed", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 outModel) :: Either String Value of
        Right (Object o) -> case KM.lookup "rcg_per_10k" o of
          Just (A.Number n) -> abs (realToFrac n - 100.0 :: Double) `shouldSatisfy` (< 1.0e-6)
          other -> expectationFailure ("expected rcg_per_10k 100.0 for model baseline, got: " <> show other)
        other -> expectationFailure ("invalid JSON: " <> show other)

    it "bases show prints clean hint when no bases installed, and bases build/show/drift work end-to-end with mock Transport" $ withHome $ \home -> do
      emptyShow <- learnIn home home ["bases", "show"]
      emptyShow `shouldSatisfy` T.isInfixOf "fisher learn bases build"

      -- Without URL configured, bases build fails cleanly without writing
      noUrl <- learnIn home home ["bases", "build"]
      noUrl `shouldSatisfy` T.isInfixOf "fisher.drift.embedding.url"
      doesFileExist (roleBasesPath home "BAAI/bge-small-en-v1.5") `shouldReturn` False

      -- Missing bases during drift without --no-embed prints actionable hint
      withRunlog (runlogPath home) seedDriftRunlog
      noBasesDrift <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure noOpTransport) (\_ -> pure Nothing) home home ["drift"]
      noBasesDrift `shouldSatisfy` T.isInfixOf "geom: skipped (no role bases found; run 'fisher learn bases build')"

      -- Build bases with --seed FILE and mock Transport
      let seedFile = home </> "custom-seed.yaml"
      BS.writeFile seedFile (TE.encodeUtf8 seedYaml)
      (tr, seenRef) <- mockEmbedTransport roleVecFor
      built <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure tr) (\_ -> pure Nothing) home home ["bases", "build", "--seed", seedFile]
      built `shouldSatisfy` T.isInfixOf "built role bases"
      built `shouldSatisfy` T.isInfixOf "dim: 16"
      doesFileExist (roleBasesPath home "test/bge-small") `shouldReturn` True
      callsBefore <- length <$> readIORef seenRef
      callsBefore `shouldSatisfy` (> 0)

      -- Re-building without --force refuses without hitting transport
      noForce <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure tr) (\_ -> pure Nothing) home home ["bases", "build", "--seed", seedFile]
      noForce `shouldSatisfy` T.isInfixOf "--force"
      (length <$> readIORef seenRef) `shouldReturn` callsBefore

      -- --force rebuilds (hitting embed cache!)
      forced <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure tr) (\_ -> pure Nothing) home home ["bases", "build", "--seed", seedFile, "--force"]
      forced `shouldSatisfy` T.isInfixOf "built role bases"
      (length <$> readIORef seenRef) `shouldReturn` callsBefore

      -- bases show prints installed metadata
      shown <- learnIn home home ["bases", "show"]
      shown `shouldSatisfy` T.isInfixOf "test/bge-small"
      shown `shouldSatisfy` T.isInfixOf "dim: 16"
      shown `shouldSatisfy` T.isInfixOf "worker"
      shown `shouldSatisfy` T.isInfixOf "demos=2"

      -- Full 4-term drift scoring using installed bases + mock Transport + embed cache
      fullOut <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure tr) (\_ -> pure Nothing) home home ["drift"]
      fullOut `shouldSatisfy` T.isInfixOf "geom: full"
      doesFileExist (embedCachePath home) `shouldReturn` True
      doesFileExist (roleBasesDir home </> "test-bge-small.json") `shouldReturn` True

    it "drift handles empty runlog, --project, --since, --kind, invalid flags, and missing --seed" $ withHome $ \home -> do
      -- Empty runlog: table mode gives import hint and creates no db; --json gives valid DriftSummary JSON
      emptyTxt <- learnIn home home ["drift", "--no-embed"]
      emptyTxt `shouldSatisfy` T.isInfixOf "no runs logged yet"
      doesFileExist (runlogPath home) `shouldReturn` False

      emptyJson <- learnIn home home ["drift", "--no-embed", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 emptyJson) :: Either String Value of
        Right (Object o) -> do
          KM.lookup "runs_scored" o `shouldBe` Just (A.Number 0)
          case KM.lookup "geom_mode" o of
            Just (String gm) -> gm `shouldSatisfy` T.isPrefixOf "skipped:"
            other -> expectationFailure ("unexpected geom_mode: " <> show other)
        other -> expectationFailure ("expected valid DriftSummary JSON on empty runlog, got: " <> show other)

      -- Invalid --since and --kind report clean errors
      badSince <- learnIn home home ["drift", "--since", "not-a-date"]
      badSince `shouldSatisfy` T.isInfixOf "--since takes"
      badKind <- learnIn home home ["drift", "--kind", "bogus"]
      badKind `shouldSatisfy` T.isInfixOf "unknown kind bogus"

      -- Missing --seed file fails cleanly
      badSeed <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure noOpTransport) (\_ -> pure Nothing) home home ["bases", "build", "--seed", home </> "missing.yaml"]
      badSeed `shouldSatisfy` T.isInfixOf "cannot read seed file"

      -- Filter by --project, --since, and --kind
      withRunlog (runlogPath home) $ \rl -> do
        seedDriftRunlog rl
        startRun rl ((newRun "other-proj" ChatRun Nothing (Just "fisher")) {nrProject = Just "/work/other", nrStartedAt = 86500})
        event rl "other-proj" 1.0 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("NOTE: ok" :: Text)])
        endRun rl "other-proj" (RunEnd 86505 (Just 0) "closed" Nothing Nothing (Just 100) (Just 1))

      projOnly <- learnIn home home ["drift", "--project", projA, "--no-embed", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 projOnly) :: Either String Value of
        Right (Object o) -> KM.lookup "runs_scored" o `shouldBe` Just (A.Number 2)
        other -> expectationFailure ("expected 2 runs for projA, got: " <> show other)

      sinceOnly <- learnIn home home ["drift", "--since", "1970-01-02", "--no-embed", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 sinceOnly) :: Either String Value of
        Right (Object o) -> KM.lookup "runs_scored" o `shouldBe` Just (A.Number 1)
        other -> expectationFailure ("expected 1 run since 1970-01-02, got: " <> show other)

      kindOnly <- learnIn home home ["drift", "--kind", "chat", "--no-embed", "--json"]
      case A.eitherDecodeStrict (TE.encodeUtf8 kindOnly) :: Either String Value of
        Right (Object o) -> KM.lookup "runs_scored" o `shouldBe` Just (A.Number 1)
        other -> expectationFailure ("expected 1 chat run, got: " <> show other)

      -- Default bundled seed builds all 8 roles cleanly with mock Transport
      (trDef, _) <- mockEmbedTransport roleVecFor
      builtDef <- learnWith (embedCfg "https://embed.test/v1/embeddings") (pure trDef) (\_ -> pure Nothing) home home ["bases", "build", "--force"]
      builtDef `shouldSatisfy` T.isInfixOf "built role bases"
      forM_ [minBound .. maxBound :: Role] $ \r ->
        builtDef `shouldSatisfy` T.isInfixOf (roleName r <> "=")
