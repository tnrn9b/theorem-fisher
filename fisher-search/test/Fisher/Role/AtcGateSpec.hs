{-# LANGUAGE DataKinds #-}

module Fisher.Role.AtcGateSpec (spec) where

import Control.Exception (throwIO)
import Data.Aeson (ToJSON (..), Value (..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust, isNothing)
import Data.Scientific (scientific)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector.Unboxed as U
import Test.Hspec

import Fisher.LLM.Embed (BehaviorEncoder (..), EmbedConfig (..), defaultEmbedConfig, formatBehaviorInput)
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http (HttpResp (..), Transport (..))
import Fisher.LLM.Types (HttpReq (..))
import Fisher.Py.Value (PyVal (..))
import Fisher.Role (Role (..), saidText, static)
import Fisher.Role.Agent (ask, roleCtx, runRole)
import Fisher.Role.AtcGate
import Fisher.Role.Contract
  ( DriftWeights (..)
  , GeomScore (..)
  , TurnDrift (..)
  , defaultWeights
  )
import Fisher.Role.Subspace (Mat, RoleOps, matFromCols, precomputeAll)
import Fisher.Search.Ask (AskError (..))
import Fisher.Task.Dials (BehaviorDials (..), DialLevel (..), defaultDials)

approxEq :: Double -> Double -> Expectation
approxEq actual expected =
  abs (actual - expected) `shouldSatisfy` (< 1.0e-6)

basisOps :: Map Role RoleOps
basisOps = case build of
  Left err -> error (T.unpack err)
  Right m -> m
  where
    build = do
      mPlanner <- matFromCols [U.fromList [1.0, 0.0, 0.0]]
      mVerifier <- matFromCols [U.fromList [0.0, 1.0, 0.0]]
      mJudge <- matFromCols [U.fromList [0.0, 0.0, 1.0]]
      let bases :: Map Role Mat
          bases = Map.fromList [(Planner, mPlanner), (Verifier, mVerifier), (Judge, mJudge)]
      precomputeAll (dwLambda defaultWeights) bases

mockEmbedTransport :: (Text -> [Double]) -> IO (Transport, IORef [Text])
mockEmbedTransport lookupVec = do
  seen <- newIORef []
  let tr =
        Transport
          { tRequest = \req _ -> do
              let inputs = case hrBody req of
                    Just (PDict kvs) -> case lookup "input" kvs of
                      Just (PList xs) -> [s | PStr s <- xs]
                      _ -> []
                    _ -> []
              modifyIORef' seen (<> inputs)
              let items =
                    [ object ["index" .= idx, "embedding" .= lookupVec txt]
                    | (idx, txt) <- zip [0 :: Int ..] inputs
                    ]
                  body = BL.toStrict (A.encode (object ["data" .= items]))
              pure (Right (HttpResp 200 [("content-type", "application/json")] body))
          , tStream = \_ _ _ -> pure (Left ConnectionError)
          }
  pure (tr, seen)

failingEmbedTransport :: Transport
failingEmbedTransport =
  Transport
    { tRequest = \_ _ -> pure (Right (HttpResp 500 [] "internal error"))
    , tStream = \_ _ _ -> pure (Left ConnectionError)
    }

throwingEmbedTransport :: Transport
throwingEmbedTransport =
  Transport
    { tRequest = \_ _ -> throwIO (userError "embed transport io boom")
    , tStream = \_ _ _ -> pure (Left ConnectionError)
    }

httpEncoderFor :: Transport -> BehaviorEncoder
httpEncoderFor tr =
  HttpEncoder
    (defaultEmbedConfig {ecUrl = "http://127.0.0.1:8080/v1/embeddings"})
    tr
    Nothing
    (const (pure Nothing))

lookupKey :: Text -> Value -> Maybe Value
lookupKey k = \case
  Object o -> KM.lookup (K.fromText k) o
  _ -> Nothing

verifierValidReply :: Text
verifierValidReply =
  "{\"accept\": true, \"reason\": \"The sketch for goal_foo is sound.\", \"suspect\": []}"

verifierPlannerLeakReply :: Text
verifierPlannerLeakReply =
  T.unlines
    [ "```blueprint"
    , "Split goal_foo into helper_a."
    , "```"
    , "```lean"
    , "lemma helper_a : True := by sorry"
    , "theorem goal_foo : True := by exact helper_a"
    , "```"
    ]

spec :: Spec
spec = describe "Fisher.Role.AtcGate" $ do
  it "parseAtcGateMode and resolveAtcGateTau handle off, auto (wired to BehaviorDials), positive floats, config.yaml fallback, and reject non-positive/NaN/garbage values" $ do
    parseAtcGateMode "off" `shouldBe` Right AtcGateOff
    parseAtcGateMode "  OFF  " `shouldBe` Right AtcGateOff
    parseAtcGateMode "auto" `shouldBe` Right AtcGateAuto
    parseAtcGateMode " Auto " `shouldBe` Right AtcGateAuto
    parseAtcGateMode "0.20" `shouldBe` Right (AtcGateTau 0.20)
    parseAtcGateMode "0.35" `shouldBe` Right (AtcGateTau 0.35)
    parseAtcGateMode "0.50" `shouldBe` Right (AtcGateTau 0.50)

    parseAtcGateMode "0" `shouldSatisfy` isLeft
    parseAtcGateMode "-0.35" `shouldSatisfy` isLeft
    parseAtcGateMode "NaN" `shouldSatisfy` isLeft
    parseAtcGateMode "Infinity" `shouldSatisfy` isLeft
    parseAtcGateMode "-Infinity" `shouldSatisfy` isLeft
    parseAtcGateMode "1e309" `shouldSatisfy` isLeft
    parseAtcGateMode "" `shouldSatisfy` isLeft
    parseAtcGateMode "   " `shouldSatisfy` isLeft
    parseAtcGateMode "not-a-mode" `shouldSatisfy` isLeft

    renderAtcGateMode AtcGateOff `shouldBe` "off"
    renderAtcGateMode AtcGateAuto `shouldBe` "auto"
    renderAtcGateMode (AtcGateTau 0.35) `shouldBe` "0.35"

    let emptyCfg = object []
        cfgEnabled :: Maybe Value -> Value
        cfgEnabled tauVal =
          object
            [ "fisher"
                .= object
                  [ "drift"
                      .= object
                        [ "gate"
                            .= object
                              ( ["enabled" .= True]
                                  <> ["tau" .= v | Just v <- [tauVal]]
                              )
                        ]
                  ]
            ]
        cfgDisabled =
          object
            [ "fisher"
                .= object
                  [ "drift"
                      .= object
                        [ "gate" .= object ["enabled" .= False, "tau" .= (0.25 :: Double)]
                        ]
                  ]
            ]

    -- Explicit CLI off overrides config.yaml
    resolveAtcGateTau (Just AtcGateOff) defaultDials (cfgEnabled (Just (toJSON (0.25 :: Double)))) `shouldBe` Nothing

    -- Auto wires to BehaviorDials -> deAtcGateTau
    resolveAtcGateTau (Just AtcGateAuto) (defaultDials {bdIndependence = DialLow}) emptyCfg `shouldBe` Just 0.20
    resolveAtcGateTau (Just AtcGateAuto) (defaultDials {bdIndependence = DialMedium}) emptyCfg `shouldBe` Just 0.35
    resolveAtcGateTau (Just AtcGateAuto) (defaultDials {bdIndependence = DialHigh}) emptyCfg `shouldBe` Just 0.50

    -- Explicit positive finite tau vs non-positive/NaN/Infinity
    resolveAtcGateTau (Just (AtcGateTau 0.42)) defaultDials emptyCfg `shouldBe` Just 0.42
    resolveAtcGateTau (Just (AtcGateTau 0.0)) defaultDials emptyCfg `shouldBe` Nothing
    resolveAtcGateTau (Just (AtcGateTau (-0.1))) defaultDials emptyCfg `shouldBe` Nothing
    resolveAtcGateTau (Just (AtcGateTau (0.0 / 0.0))) defaultDials emptyCfg `shouldBe` Nothing
    resolveAtcGateTau (Just (AtcGateTau (1.0 / 0.0))) defaultDials emptyCfg `shouldBe` Nothing

    -- Config fallback when CLI mode is Nothing
    resolveAtcGateTau Nothing defaultDials emptyCfg `shouldBe` Nothing
    resolveAtcGateTau Nothing defaultDials cfgDisabled `shouldBe` Nothing
    resolveAtcGateTau Nothing defaultDials (cfgEnabled (Just (toJSON (0.45 :: Double)))) `shouldBe` Just 0.45
    resolveAtcGateTau Nothing defaultDials (cfgEnabled Nothing) `shouldBe` Just 0.35
    resolveAtcGateTau Nothing defaultDials (cfgEnabled (Just (toJSON (0.0 :: Double)))) `shouldBe` Just 0.35
    resolveAtcGateTau Nothing defaultDials (cfgEnabled (Just (toJSON (-0.2 :: Double)))) `shouldBe` Just 0.35
    resolveAtcGateTau Nothing defaultDials (cfgEnabled (Just (String "invalid"))) `shouldBe` Just 0.35
    resolveAtcGateTau Nothing defaultDials (cfgEnabled (Just (Number (scientific 1 400)))) `shouldBe` Just 0.35

  it "extractRoleFreeCtxHist excludes system messages so >400-char system prompts never crowd out task context" $ do
    let bigSys = T.replicate 600 "S" <> " ROLE_VERIFIER_SYSTEM_PROMPT"
        msgs =
          [ ("system", bigSys)
          , ("user", "Goal: prove goal_foo")
          ]
        (ctx, hist) = extractRoleFreeCtxHist msgs
    ctx `shouldBe` "Goal: prove goal_foo"
    hist `shouldBe` ""
    let formatted = formatBehaviorInput ctx hist verifierValidReply
    formatted `shouldSatisfy` T.isInfixOf "Goal: prove goal_foo"
    formatted `shouldNotSatisfy` T.isInfixOf "ROLE_VERIFIER_SYSTEM_PROMPT"

    let multiMsgs =
          [ ("system", bigSys)
          , ("user", "Sketch for goal_foo")
          , ("assistant", "Previous draft reply")
          , ("user", "Please return valid JSON for goal_foo")
          ]
        (ctx2, hist2) = extractRoleFreeCtxHist multiMsgs
    ctx2 `shouldBe` "Please return valid JSON for goal_foo"
    hist2 `shouldSatisfy` T.isInfixOf "Sketch for goal_foo"
    hist2 `shouldSatisfy` T.isInfixOf "Previous draft reply"
    hist2 `shouldNotSatisfy` T.isInfixOf "ROLE_VERIFIER_SYSTEM_PROMPT"

    let noUserMsgs =
          [ ("system", bigSys)
          , ("assistant", "first assistant note")
          , ("assistant", "second assistant note")
          ]
    extractRoleFreeCtxHist noUserMsgs `shouldBe` ("second assistant note", "first assistant note")
    extractRoleFreeCtxHist [("system", bigSys)] `shouldBe` ("", "")
    extractRoleFreeCtxHist [] `shouldBe` ("", "")

  it "atcAskGate admits immediately (1 raw call, regenerated=false) when E <= tau" $ do
    (tr, embedInputs) <- mockEmbedTransport (const [0.0, 1.0, 0.0])
    gate <- newRoleDriftGate defaultAtcGateConfig (httpEncoderFor tr) (Just basisOps) "full"

    -- scoreCandidateTurn returns GeomComputed and Just zHat
    let bigSys = T.replicate 500 "X"
        msgs = [("system", bigSys), ("user", "Review the sketch for goal_foo.")]
    (tdPre, mZHat) <- scoreCandidateTurn gate Verifier msgs verifierValidReply
    tdEnergy tdPre `approxEq` 0.0
    mZHat `shouldSatisfy` isJust

    -- Embed input was role-free and excluded system prompt
    seenInputs <- readIORef embedInputs
    length seenInputs `shouldBe` 1
    head seenInputs `shouldSatisfy` T.isInfixOf "Review the sketch for goal_foo."
    head seenInputs `shouldNotSatisfy` T.isInfixOf (T.replicate 50 "X")

    -- Through AgentM.ask + withDriftGate
    rawCalls <- newIORef (0 :: Int)
    spent <- newIORef ([] :: [(Role, Double)])
    events <- newIORef ([] :: [(Role, Text, Value)])
    let askFn _ _ = do
          atomicModifyIORef' rawCalls (\n -> (n + 1, ()))
          pure (Right (verifierValidReply, 0.02))
        spendFn r d = modifyIORef' spent (<> [(r, d)])
        evFn r k v = modifyIORef' events (<> [(r, k, v)])
        ctx = withDriftGate (Just gate) (roleCtx @'Verifier askFn Nothing spendFn evFn)

    res <- runRole ctx (ask [("system", static bigSys), ("user", static "Review the sketch for goal_foo.")])
    case res of
      Right (said, dollars) -> do
        saidText said `shouldBe` verifierValidReply
        dollars `approxEq` 0.02
      Left err -> expectationFailure ("expected Right, got " <> show err)

    readIORef rawCalls `shouldReturn` 1
    readIORef spent `shouldReturn` [(Verifier, 0.02)]
    readAtcGateStats gate `shouldReturn` AtcGateStats 1 0 0 0.0

    evs <- readIORef events
    length evs `shouldBe` 1
    let (evRole, evKind, evVal) = head evs
    evRole `shouldBe` Verifier
    evKind `shouldBe` "atc_gate"
    lookupKey "role" evVal `shouldBe` Just (String "verifier")
    lookupKey "regenerated" evVal `shouldBe` Just (Bool False)
    lookupKey "admitted" evVal `shouldBe` Just (String "original")
    lookupKey "post_E" evVal `shouldBe` Just Null
    lookupKey "geom_mode" evVal `shouldBe` Just (String "full")
    lookupKey "regen_dollars" evVal `shouldBe` Just (Number 0)

    rep <- atcGateReportJson gate
    lookupKey "tau" rep `shouldBe` Just (toJSON (0.35 :: Double))
    lookupKey "geom_mode" rep `shouldBe` Just (String "full")
    lookupKey "checked" rep `shouldBe` Just (toJSON (1 :: Int))
    lookupKey "regenerated" rep `shouldBe` Just (toJSON (0 :: Int))
    lookupKey "fallbacks" rep `shouldBe` Just (toJSON (0 :: Int))

    -- Initial rawAsk failure returns Left immediately without touching stats or emitting events
    let failAsk _ _ = pure (Left (AskFailed "upstream down"))
        failCtx = withDriftGate (Just gate) (roleCtx @'Verifier failAsk Nothing spendFn evFn)
    failRes <- runRole failCtx (ask [("user", static "Review goal_foo.")])
    fmap (\(s, d) -> (saidText s, d)) failRes `shouldBe` Left (AskFailed "upstream down")
    readAtcGateStats gate `shouldReturn` AtcGateStats 1 0 0 0.0
    length <$> readIORef events `shouldReturn` 1

    -- agcMaxRegen = 0 admits original even when E > tau without regenerating
    gateNoRegen <- newRoleDriftGate (defaultAtcGateConfig {agcMaxRegen = 0}) NoEncoder Nothing "symbolic_only"
    noRegenCalls <- newIORef (0 :: Int)
    noRegenEvents <- newIORef ([] :: [(Text, Value)])
    resNR <-
      atcAskGate
        gateNoRegen
        Verifier
        [("user", "Review goal_foo.")]
        (\_ -> atomicModifyIORef' noRegenCalls (\n -> (n + 1, ())) >> pure (Right (verifierPlannerLeakReply, 0.01)))
        (\_ -> pure ())
        (\k v -> modifyIORef' noRegenEvents (<> [(k, v)]))
    resNR `shouldBe` Right (verifierPlannerLeakReply, 0.01)
    readIORef noRegenCalls `shouldReturn` 1
    readAtcGateStats gateNoRegen `shouldReturn` AtcGateStats 1 0 0 0.0
    nrEvs <- readIORef noRegenEvents
    lookupKey "regenerated" (snd (head nrEvs)) `shouldBe` Just (Bool False)
    lookupKey "admitted" (snd (head nrEvs)) `shouldBe` Just (String "original")
    let statsVal = toJSON (AtcGateStats 1 0 0 0.0)
    lookupKey "checked" statsVal `shouldBe` Just (toJSON (1 :: Int))
    lookupKey "regen_dollars" statsVal `shouldBe` Just (toJSON (0.0 :: Double))

  it "atcAskGate runs 1 constrained regeneration when E > tau, logs atc_gate JSON, charges both calls' dollars, updates AtcGateStats, and admits regenerated reply when post_E <= pre_E" $ do
    let embedFor txt
          | "blueprint" `T.isInfixOf` txt = [1.0, 0.0, 0.0] -- Planner subspace!
          | otherwise = [0.0, 1.0, 0.0] -- Verifier subspace
    (tr, _) <- mockEmbedTransport embedFor
    gate <- newRoleDriftGate defaultAtcGateConfig (httpEncoderFor tr) (Just basisOps) "full"

    callMsgs <- newIORef ([] :: [[(Text, Text)]])
    replies <- newIORef [Right (verifierPlannerLeakReply, 0.03), Right (verifierValidReply, 0.04)]
    spent <- newIORef ([] :: [Double])
    events <- newIORef ([] :: [(Text, Value)])

    let rawAsk msgs = do
          modifyIORef' callMsgs (<> [msgs])
          atomicModifyIORef' replies $ \case
            [] -> ([], Left (AskFailed "no more replies"))
            (x : xs) -> (xs, x)
        spend d = modifyIORef' spent (<> [d])
        ev k v = modifyIORef' events (<> [(k, v)])

    let initMsgs = [("system", "You are the verifier."), ("user", "Verify sketch for goal_foo.")]
    res <- atcAskGate gate Verifier initMsgs rawAsk spend ev
    case res of
      Right (chosen, totalDollars) -> do
        chosen `shouldBe` verifierValidReply
        totalDollars `approxEq` 0.07
      Left err -> expectationFailure ("expected Right, got " <> show err)

    readIORef spent `shouldReturn` [0.03, 0.04]
    cs <- readIORef callMsgs
    length cs `shouldBe` 2
    let regenMsgs = cs !! 1
    length regenMsgs `shouldBe` 4
    fst (regenMsgs !! 2) `shouldBe` "assistant"
    snd (regenMsgs !! 2) `shouldBe` verifierPlannerLeakReply
    fst (regenMsgs !! 3) `shouldBe` "user"
    let hint = snd (regenMsgs !! 3)
    hint `shouldSatisfy` T.isInfixOf "verifier"
    hint `shouldSatisfy` T.isInfixOf "planner"
    hint `shouldSatisfy` T.isInfixOf "propose_plan"
    hint `shouldSatisfy` T.isInfixOf "obl_valid_verdict_json"
    hint `shouldSatisfy` T.isInfixOf "prh_unauthorized_plan"

    st <- readAtcGateStats gate
    agsChecked st `shouldBe` 1
    agsRegenerated st `shouldBe` 1
    agsFallbacks st `shouldBe` 0
    agsRegenDollars st `approxEq` 0.04

    evs <- readIORef events
    length evs `shouldBe` 1
    let (evKind, evVal) = head evs
    evKind `shouldBe` "atc_gate"
    lookupKey "role" evVal `shouldBe` Just (String "verifier")
    lookupKey "top_leaked" evVal `shouldBe` Just (String "planner")
    lookupKey "post_top_leaked" evVal `shouldBe` Just Null
    lookupKey "tau" evVal `shouldBe` Just (toJSON (0.35 :: Double))
    lookupKey "geom_mode" evVal `shouldBe` Just (String "full")
    lookupKey "regenerated" evVal `shouldBe` Just (Bool True)
    lookupKey "admitted" evVal `shouldBe` Just (String "regenerated")
    lookupKey "regen_dollars" evVal `shouldBe` Just (toJSON (0.04 :: Double))
    -- All required spec §5.2 keys must exist
    let requiredKeys =
          [ "role", "pre_E", "post_E", "d_out", "d_leak", "d_ling", "d_logic"
          , "post_d_out", "post_d_leak", "post_d_ling", "post_d_logic"
          , "top_leaked", "post_top_leaked", "tau", "geom_mode"
          , "regenerated", "admitted", "regen_dollars"
          ]
    mapM_ (\k -> lookupKey k evVal `shouldSatisfy` isJust) requiredKeys
    case (lookupKey "pre_E" evVal, lookupKey "post_E" evVal) of
      (Just (Number preE), Just (Number postE)) -> do
        preE `shouldSatisfy` (> 0.35)
        postE `shouldSatisfy` (<= preE)
      other -> expectationFailure ("expected numeric pre_E and post_E, got " <> show other)

  it "atcAskGate falls back to original reply when regeneration increases drift energy (monotonic guard) or returns AskFailed, and propagates AskNoCredit" $ do
    -- Subcase 1: Monotonic energy guard (t1 worse than t0 -> fallback to t0)
    let embedMono txt
          | "blueprint" `T.isInfixOf` txt = [1.0, 0.0, 0.0] -- full drift (d_out=1, d_leak=1) + symbolic violations
          | otherwise = [0.6, 0.8, 0.0] -- mild geometric drift (d_out=0.36, d_leak=0.36 => E=0.72 > 0.35), valid JSON
    (trMono, _) <- mockEmbedTransport embedMono
    gateMono <- newRoleDriftGate defaultAtcGateConfig (httpEncoderFor trMono) (Just basisOps) "full"

    repliesMono <- newIORef [Right (verifierValidReply, 0.01), Right (verifierPlannerLeakReply, 0.02)]
    spentMono <- newIORef ([] :: [Double])
    eventsMono <- newIORef ([] :: [(Text, Value)])
    let rawAskMono _ = atomicModifyIORef' repliesMono (\case [] -> ([], Left (AskFailed "eof")); (x : xs) -> (xs, x))
        initMsgs = [("user", "Verify sketch for goal_foo.")]

    resMono <- atcAskGate gateMono Verifier initMsgs rawAskMono (\d -> modifyIORef' spentMono (<> [d])) (\k v -> modifyIORef' eventsMono (<> [(k, v)]))
    case resMono of
      Right (chosen, totalDollars) -> do
        chosen `shouldBe` verifierValidReply
        totalDollars `approxEq` 0.03
      Left err -> expectationFailure ("expected Right fallback, got " <> show err)

    readIORef spentMono `shouldReturn` [0.01, 0.02]
    stMono <- readAtcGateStats gateMono
    agsChecked stMono `shouldBe` 1
    agsRegenerated stMono `shouldBe` 1
    agsFallbacks stMono `shouldBe` 1
    agsRegenDollars stMono `approxEq` 0.02
    evsMono <- readIORef eventsMono
    lookupKey "admitted" (snd (head evsMono)) `shouldBe` Just (String "fallback_original")
    lookupKey "regenerated" (snd (head evsMono)) `shouldBe` Just (Bool True)

    -- Subcase 2: AskFailed on regeneration -> fallback to original t0
    gateFail <- newRoleDriftGate defaultAtcGateConfig NoEncoder Nothing "symbolic_only"
    repliesFail <- newIORef [Right (verifierPlannerLeakReply, 0.05), Left (AskFailed "rate limit")]
    spentFail <- newIORef ([] :: [Double])
    eventsFail <- newIORef ([] :: [(Text, Value)])
    let rawAskFail _ = atomicModifyIORef' repliesFail (\case [] -> ([], Left (AskFailed "eof")); (x : xs) -> (xs, x))

    resFail <- atcAskGate gateFail Verifier initMsgs rawAskFail (\d -> modifyIORef' spentFail (<> [d])) (\k v -> modifyIORef' eventsFail (<> [(k, v)]))
    case resFail of
      Right (chosen, totalDollars) -> do
        chosen `shouldBe` verifierPlannerLeakReply
        totalDollars `approxEq` 0.05
      Left err -> expectationFailure ("expected Right fallback on AskFailed, got " <> show err)

    readIORef spentFail `shouldReturn` [0.05]
    readAtcGateStats gateFail `shouldReturn` AtcGateStats 1 1 1 0.0
    evsFail <- readIORef eventsFail
    lookupKey "admitted" (snd (head evsFail)) `shouldBe` Just (String "fallback_original")
    lookupKey "regenerated" (snd (head evsFail)) `shouldBe` Just (Bool True)
    lookupKey "post_E" (snd (head evsFail)) `shouldBe` Just Null

    -- Subcase 3: AskNoCredit on regeneration -> propagate Left AskNoCredit
    gateNC <- newRoleDriftGate defaultAtcGateConfig NoEncoder Nothing "symbolic_only"
    repliesNC <- newIORef [Right (verifierPlannerLeakReply, 0.05), Left AskNoCredit]
    spentNC <- newIORef ([] :: [Double])
    eventsNC <- newIORef ([] :: [(Text, Value)])
    let rawAskNC _ = atomicModifyIORef' repliesNC (\case [] -> ([], Left (AskFailed "eof")); (x : xs) -> (xs, x))

    resNC <- atcAskGate gateNC Verifier initMsgs rawAskNC (\d -> modifyIORef' spentNC (<> [d])) (\k v -> modifyIORef' eventsNC (<> [(k, v)]))
    resNC `shouldBe` Left AskNoCredit
    readIORef spentNC `shouldReturn` [0.05]
    readAtcGateStats gateNC `shouldReturn` AtcGateStats 1 1 0 0.0
    evsNC <- readIORef eventsNC
    lookupKey "admitted" (snd (head evsNC)) `shouldBe` Just (String "no_credit")
    lookupKey "regenerated" (snd (head evsNC)) `shouldBe` Just (Bool True)

  it "atcAskGate degrades cleanly to symbolic+linguistic gating under NoEncoder / no bases" $ do
    gate <- newRoleDriftGate defaultAtcGateConfig NoEncoder Nothing "symbolic_only"
    let initMsgs = [("user", "Verify sketch for goal_foo.")]

    (tdClean, mZClean) <- scoreCandidateTurn gate Verifier initMsgs verifierValidReply
    mZClean `shouldSatisfy` isNothing
    case tdGeom tdClean of
      GeomSkipped _ -> pure ()
      other -> expectationFailure ("expected GeomSkipped, got " <> show other)
    tdEnergy tdClean `approxEq` 0.0

    -- Drifted reply still caught by symbolic + linguistic scoring and regenerated cleanly
    replies <- newIORef [Right (verifierPlannerLeakReply, 0.01), Right (verifierValidReply, 0.01)]
    events <- newIORef ([] :: [(Text, Value)])
    let rawAsk _ = atomicModifyIORef' replies (\case [] -> ([], Left (AskFailed "eof")); (x : xs) -> (xs, x))
    res <- atcAskGate gate Verifier initMsgs rawAsk (\_ -> pure ()) (\k v -> modifyIORef' events (<> [(k, v)]))
    case res of
      Right (chosen, d) -> do
        chosen `shouldBe` verifierValidReply
        d `approxEq` 0.02
      Left err -> expectationFailure ("expected Right, got " <> show err)

    evs <- readIORef events
    let evVal = snd (head evs)
    lookupKey "geom_mode" evVal `shouldBe` Just (String "symbolic_only")
    lookupKey "d_out" evVal `shouldBe` Just Null
    lookupKey "d_leak" evVal `shouldBe` Just Null
    lookupKey "top_leaked" evVal `shouldBe` Just Null
    lookupKey "admitted" evVal `shouldBe` Just (String "regenerated")

    -- HTTP embedding failure also degrades cleanly to symbolic+linguistic gating
    gateErr <- newRoleDriftGate defaultAtcGateConfig (httpEncoderFor failingEmbedTransport) (Just basisOps) "full"
    eventsErr <- newIORef ([] :: [(Text, Value)])
    resErr <- atcAskGate gateErr Verifier initMsgs (\_ -> pure (Right (verifierValidReply, 0.01))) (\_ -> pure ()) (\k v -> modifyIORef' eventsErr (<> [(k, v)]))
    case resErr of
      Right (chosen, d) -> do
        chosen `shouldBe` verifierValidReply
        d `approxEq` 0.01
      Left err -> expectationFailure ("expected Right under embed error, got " <> show err)
    evsErr <- readIORef eventsErr
    lookupKey "geom_mode" (snd (head evsErr)) `shouldBe` Just (String "embed_error")
    lookupKey "admitted" (snd (head evsErr)) `shouldBe` Just (String "original")

  it "scoreCandidateTurn and atcAskGate catch synchronous embedBatch IOExceptions, degrade to geom_mode=embed_error, and still catch symbolic violations and regenerate" $ do
    gate <- newRoleDriftGate defaultAtcGateConfig (httpEncoderFor throwingEmbedTransport) (Just basisOps) "full"
    let initMsgs = [("user", "Verify sketch for goal_foo.")]

    -- scoreCandidateTurn degrades cleanly instead of throwing IOException
    (tdClean, mZClean) <- scoreCandidateTurn gate Verifier initMsgs verifierValidReply
    mZClean `shouldSatisfy` isNothing
    case tdGeom tdClean of
      GeomSkipped reason -> reason `shouldSatisfy` T.isInfixOf "embed transport io boom"
      other -> expectationFailure ("expected GeomSkipped on IOException, got " <> show other)
    tdEnergy tdClean `approxEq` 0.0

    (tdLeak, mZLeak) <- scoreCandidateTurn gate Verifier initMsgs verifierPlannerLeakReply
    mZLeak `shouldSatisfy` isNothing
    case tdGeom tdLeak of
      GeomSkipped reason -> reason `shouldSatisfy` T.isInfixOf "embed transport io boom"
      other -> expectationFailure ("expected GeomSkipped on IOException, got " <> show other)
    tdEnergy tdLeak `shouldSatisfy` (> 0.35)

    -- atcAskGate does not abort when embedBatch throws IOException; catches symbolic violation and regenerates
    replies <- newIORef [Right (verifierPlannerLeakReply, 0.01), Right (verifierValidReply, 0.02)]
    spent <- newIORef ([] :: [Double])
    events <- newIORef ([] :: [(Text, Value)])
    let rawAsk _ = atomicModifyIORef' replies (\case [] -> ([], Left (AskFailed "eof")); (x : xs) -> (xs, x))
    res <-
      atcAskGate
        gate
        Verifier
        initMsgs
        rawAsk
        (\d -> modifyIORef' spent (<> [d]))
        (\k v -> modifyIORef' events (<> [(k, v)]))
    case res of
      Right (chosen, totalDollars) -> do
        chosen `shouldBe` verifierValidReply
        totalDollars `approxEq` 0.03
      Left err -> expectationFailure ("expected Right after embed IOException regeneration, got " <> show err)

    readIORef spent `shouldReturn` [0.01, 0.02]
    st <- readAtcGateStats gate
    agsChecked st `shouldBe` 1
    agsRegenerated st `shouldBe` 1
    agsFallbacks st `shouldBe` 0
    agsRegenDollars st `approxEq` 0.02

    evs <- readIORef events
    length evs `shouldBe` 1
    let (evKind, evVal) = head evs
    evKind `shouldBe` "atc_gate"
    lookupKey "geom_mode" evVal `shouldBe` Just (String "embed_error")
    lookupKey "regenerated" evVal `shouldBe` Just (Bool True)
    lookupKey "admitted" evVal `shouldBe` Just (String "regenerated")
    lookupKey "d_out" evVal `shouldBe` Just Null
    lookupKey "d_leak" evVal `shouldBe` Just Null
    lookupKey "post_d_out" evVal `shouldBe` Just Null
    lookupKey "post_d_leak" evVal `shouldBe` Just Null

isLeft :: Either a b -> Bool
isLeft = either (const True) (const False)
