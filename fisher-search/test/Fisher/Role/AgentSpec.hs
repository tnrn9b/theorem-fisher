{-# LANGUAGE DataKinds #-}

module Fisher.Role.AgentSpec (spec) where

import Control.Concurrent (forkIO, threadDelay)
import Control.Concurrent.MVar (newEmptyMVar, newMVar, putMVar, takeMVar, tryReadMVar)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.ByteString as BS
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef)
import Data.Maybe (isNothing)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Learn.Lessons (defaultLimits)
import Fisher.Learn.Mine (MineEnv (..), MineReport (..), mineRun, mineRunWithGate)
import Fisher.Lessons.File (loadTemplates)
import Fisher.Role (Prompt, Role (..), partText, roleName, saidText, static, toPrompt)
import Fisher.Role.Agent
import qualified Fisher.Runlog as RL
import Fisher.Search.Check (AxiomPolicy (..), LeanRun (..), Probe (..), standardAxioms)
import Fisher.Search.GraphHarness (keyLean, oneRoot, simFor)
import Fisher.Search.GraphJobs (Ask, AskError (..), Asked (..), Checker (..))
import Fisher.Search.GraphRun
  ( GraphEnv (..)
  , GraphReport (..)
  , Job (..)
  , Kind (..)
  , Out (..)
  , defaultGraphConfig
  , runGraph
  , runGraphWithGate
  )
import Fisher.Search.Orchestrate (Entry (..), Script (..), attemptKey, emptyScript, simOrchestrator)
import Fisher.Search.Review (jsonObject, textOr)
import Fisher.Search.Scheduler (AttemptSpec (..), SearchEnv (..), plainResult)
import Fisher.Search.Scripted (accept, plan, withProof)

-- "runRole is the only way in": AgentM's constructor is not exported and
-- it has no MonadIO instance, so a job in AgentM r runs only through
-- runRole with a RoleCtx r, and does IO only through ask, askTwice, check
-- and event. That is a compile-level fact; there is no test body for it.

-- | An Ask that replies with the given texts in turn, 0.25 dollars each,
-- recording the role and the messages of every call.
scripted :: [Either AskError Text] -> IO (Ask, IORef [(Role, [(Text, Text)])])
scripted replies = do
  left <- newIORef replies
  calls <- newIORef []
  let ask' role msgs = do
        modifyIORef' calls (++ [(role, msgs)])
        next <- atomicModifyIORef' left (\case [] -> ([], Left (AskFailed "no more replies")); (x : xs) -> (xs, x))
        pure (fmap (\t -> (t, 0.25)) next)
  pure (ask', calls)

-- | Spend and event writers that record the role's name with each entry,
-- and readers of what they recorded.
recorders :: IO (Role -> Double -> IO (), Role -> Text -> Value -> IO (), IO [(Text, Double)], IO [(Text, Text)])
recorders = do
  spent <- newIORef []
  events <- newIORef []
  pure
    ( \r d -> modifyIORef' spent (++ [(roleName r, d)])
    , \r n _ -> modifyIORef' events (++ [(roleName r, n)])
    , readIORef spent
    , readIORef events
    )

prompt :: Text -> Prompt
prompt t = [("user", static t)]

spec :: Spec
spec = describe "the role monad" $ do
  it "ask charges the role's dollars and names the role in events" $ do
    (ask', calls) <- scripted [Right "ok"]
    (spend, ev, spent, events) <- recorders
    let ctx = roleCtx @'Planner ask' Nothing spend ev
    r <- runRole ctx $ do
      a <- ask (prompt "hello")
      event "planned" (String "x")
      pure a
    fmap (\(s, d) -> (saidText s, d)) r `shouldBe` Right ("ok", 0.25)
    spent >>= (`shouldBe` [("planner", 0.25)])
    events >>= (`shouldBe` [("planner", "planned")])
    readIORef calls >>= (`shouldBe` [(Planner, [("user", "hello")])])

  it "askTwice retries once on a refused reply and feeds it back" $ do
    (ask', calls) <- scripted [Right "bad reply", Right "good"]
    (spend, ev, spent, _) <- recorders
    let msgsFor = \case
          Nothing -> prompt "go"
          Just (p, e) -> prompt "go" ++ [("assistant", p), ("user", static e)]
        readReply s = let t = saidText s in pure (if t == "good" then Right t else Left ("refused: " <> t))
    r <- runRole (roleCtx @'Verifier ask' Nothing spend ev) (askTwice msgsFor static readReply)
    case r of
      Asked d (Right t) -> (d, t) `shouldBe` (0.5, "good")
      _ -> expectationFailure "expected Asked with a reply"
    cs <- readIORef calls
    length cs `shouldBe` 2
    map fst cs `shouldBe` [Verifier, Verifier]
    let second = T.unlines (map snd (snd (cs !! 1)))
    second `shouldSatisfy` T.isInfixOf "bad reply"
    second `shouldSatisfy` T.isInfixOf "refused: bad reply"
    spent >>= (`shouldBe` [("verifier", 0.25), ("verifier", 0.25)])

  it "askTwice stops at NoCredit" $ do
    (ask', calls) <- scripted [Left AskNoCredit, Right "never"]
    (spend, ev, spent, _) <- recorders
    r <- runRole (roleCtx @'Planner ask' Nothing spend ev) (askTwice (const (prompt "go")) static (\s -> pure (Right (saidText s) :: Either Text Text)))
    case r of
      NoCredit d -> d `shouldBe` 0
      _ -> expectationFailure "expected NoCredit"
    length <$> readIORef calls >>= (`shouldBe` 1)
    spent >>= (`shouldBe` [])

  it "check runs under the lock" $ withSystemTempDirectory "fisher-agent" $ \root -> do
    active <- newIORef (0 :: Int)
    most <- newIORef (0 :: Int)
    let enter = do
          n <- atomicModifyIORef' active (\a -> (a + 1, a + 1))
          atomicModifyIORef' most (\m -> (max m n, ()))
        leave = atomicModifyIORef' active (\a -> (a - 1, ()))
        lean = LeanRun $ \_ _ -> do
          enter
          threadDelay 10000
          leave
          pure (0, "")
    lock <- newMVar ()
    let ck = Checker lean (AxiomPolicy standardAxioms False) root "Main.lean" lock
    (spend, ev, _, _) <- recorders
    (ask', _) <- scripted []
    let ctx = roleCtx @'Verifier ask' (Just ck) spend ev
    -- another thread's check holds the lock for 200 ms
    takeMVar lock
    enter
    done <- newEmptyMVar
    _ <- forkIO (runRole ctx (check "theorem t : True := trivial" ["t"]) >>= putMVar done)
    threadDelay 200000
    tryReadMVar done >>= (`shouldSatisfy` isNothing)
    leave
    putMVar lock ()
    p <- takeMVar done
    prExit p `shouldBe` 0
    readIORef most >>= (`shouldBe` 1)

  it "askTwice's reader runs in the role monad: its check is the role's, and its event is tagged" $ do
    (ask', calls) <- scripted [Right "first", Right "second"]
    (spend, ev, spent, events) <- recorders
    let readReply s = do
          event "read" (String (saidText s))
          pure (if saidText s == "second" then Right (saidText s) else Left "not yet")
    r <- runRole (roleCtx @'Planner ask' Nothing spend ev) (askTwice (const (prompt "go")) static readReply)
    case r of
      Asked d (Right t) -> (d, t) `shouldBe` (0.5, "second")
      _ -> expectationFailure "expected Asked with a reply"
    length <$> readIORef calls >>= (`shouldBe` 2)
    events >>= (`shouldBe` [("planner", "read"), ("planner", "read")])
    spent >>= (`shouldBe` [("planner", 0.25), ("planner", 0.25)])

  it "withChecker runs its action with the role's checker, under the lock" $ withSystemTempDirectory "fisher-agent" $ \root -> do
    lock <- newMVar ()
    let ck = Checker (LeanRun (\_ _ -> pure (0, ""))) (AxiomPolicy standardAxioms False) root "Main.lean" lock
    (spend, ev, _, _) <- recorders
    (ask', _) <- scripted []
    (rel, held) <- runRole (roleCtx @'Verifier ask' (Just ck) spend ev) (withChecker (\c -> (,) (ckRel c) . isNothing <$> tryReadMVar (ckLock c)))
    rel `shouldBe` "Main.lean"
    -- the lock is taken while the action runs, and given back after
    held `shouldBe` True
    tryReadMVar lock >>= (`shouldSatisfy` (not . isNothing))

  it "excerpt and oneLineOf keep the role of what was said" $ do
    (ask', _) <- scripted [Right "```blueprint\nsplit on n\n```"]
    (spend, ev, _, _) <- recorders
    r <- runRole (roleCtx @'Planner ask' Nothing spend ev) (ask (prompt "go"))
    case r of
      Right (s, _) -> do
        let piece = excerpt (\t -> if "split" `T.isInfixOf` t then Right (T.strip (T.drop 13 (T.dropEnd 4 t)), T.length t) else Left ("no split" :: Text)) s
        fmap (\(p, n) -> (partText (toPrompt p), n)) piece `shouldBe` Right ("split on n", 27)
        fmap fst (excerpt (const (Left ("refused" :: Text) :: Either Text (Text, ()))) s) `shouldBe` Left "refused"
        partText (toPrompt (oneLineOf 300 s)) `shouldBe` "```blueprint split on n ```"
        partText (toPrompt (oneLineOf 15 s)) `shouldBe` "```blueprint sp"
      Left _ -> expectationFailure "expected a reply"

  it "excerpt accepts a piece the reader decodes from the reply (a JSON string)" $ do
    (ask', _) <- scripted [Right "{\"reason\": \"lemma \\\"a\\\" fails\\nat n = 0\"}"]
    (spend, ev, _, _) <- recorders
    r <- runRole (roleCtx @'Verifier ask' Nothing spend ev) (ask (prompt "go"))
    case r of
      Right (s, _) -> do
        let reason t = maybe (Left ("no reason" :: Text)) (\x -> Right (x, ())) (jsonObject t >>= textOr "reason")
        fmap (saidText . fst) (excerpt reason s) `shouldBe` Right "lemma \"a\" fails\nat n = 0"
      Left _ -> expectationFailure "expected a reply"

  it "a judge context has no checker" $ do
    (ask', _) <- scripted []
    (spend, ev, _, _) <- recorders
    let ctx = roleCtx @'Judge ask' Nothing spend ev
    isNothing (rcCheck ctx) `shouldBe` True

  it "withAskGate intercepts AgentM.ask and askTwice with the role's Role value, spend writer, and event writer while Nothing leaves ask unchanged" $ do
    (ask', calls) <- scripted [Right "first", Right "bad", Right "good", Right "plain"]
    (spend, ev, spent, events) <- recorders
    gateLog <- newIORef ([] :: [(Role, [(Text, Text)])])
    let gate :: AskGate
        gate role msgs rawAsk spend' ev' = do
          atomicModifyIORef' gateLog (\xs -> (xs ++ [(role, msgs)], ()))
          res <- rawAsk msgs
          case res of
            Left e -> pure (Left e)
            Right (t, d) -> do
              spend' (d + 0.10)
              ev' "gate_checked" (String (roleName role))
              pure (Right (t, d + 0.10))

    -- ask with gate attached
    let plannerCtx = withAskGate (Just gate) (roleCtx @'Planner ask' Nothing spend ev)
    r1 <- runRole plannerCtx (ask (prompt "hello"))
    fmap (\(s, d) -> (saidText s, d)) r1 `shouldBe` Right ("first", 0.35)

    -- askTwice with gate attached: first reply refused -> second reply accepted -> gate called twice
    let verifierCtx = withAskGate (Just gate) (roleCtx @'Verifier ask' Nothing spend ev)
        msgsFor = \case
          Nothing -> prompt "check"
          Just (p, e) -> prompt "check" ++ [("assistant", p), ("user", static e)]
        readReply s = pure (if saidText s == "good" then Right (saidText s) else Left ("refused: " <> saidText s))
    r2 <- runRole verifierCtx (askTwice msgsFor static readReply)
    case r2 of
      Asked d (Right t) -> (abs (d - 0.70) < 1e-9, t) `shouldBe` (True, "good")
      _ -> expectationFailure "expected Asked with gated reply"

    -- withAskGate Nothing clears the gate and leaves ask unchanged
    let clearedCtx = withAskGate Nothing plannerCtx
    r3 <- runRole clearedCtx (ask (prompt "unwrapped"))
    fmap (\(s, d) -> (saidText s, d)) r3 `shouldBe` Right ("plain", 0.25)

    readIORef gateLog >>= (`shouldBe` [(Planner, [("user", "hello")]), (Verifier, [("user", "check")]), (Verifier, [("user", "check"), ("assistant", "bad"), ("user", "refused: bad")])])
    length <$> readIORef calls >>= (`shouldBe` 4)
    spent >>= (`shouldBe` [("planner", 0.35), ("verifier", 0.35), ("verifier", 0.35), ("planner", 0.25)])
    events >>= (`shouldBe` [("planner", "gate_checked"), ("verifier", "gate_checked"), ("verifier", "gate_checked")])

  it "runGraphWithGate invokes the gate on Planner and Verifier calls without breaking runGraph" $ do
    let runWith :: Bool -> IO (GraphReport, [Role], [Role], [(Role, Text, Value)])
        runWith useGate = withSystemTempDirectory "graph-gate" $ \root -> do
          BS.writeFile (root </> "F.lean") (TE.encodeUtf8 oneRoot)
          gatedRoles <- newIORef ([] :: [Role])
          askedRoles <- newIORef ([] :: [Role])
          roleEvs <- newIORef ([] :: [(Role, Text, Value)])
          let gate :: AskGate
              gate role msgs rawAsk spend' ev' = do
                atomicModifyIORef' gatedRoles (\xs -> (xs ++ [role], ()))
                res <- rawAsk msgs
                case res of
                  Right (_, d) -> spend' d >> ev' "atc_gate_test" (object ["role" .= roleName role])
                  Left _ -> pure ()
                pure res
              ask' role _ = do
                atomicModifyIORef' askedRoles (\xs -> (xs ++ [role], ()))
                pure $ case role of
                  Planner -> Right (plan [("l1", "P")] "theorem r1 : A" "exact use l1", 0.1)
                  Verifier -> Right (accept, 0.05)
                  _ -> Left (AskFailed "unexpected role")
              workerOut sp =
                let proof = if asGoal sp == "r1" then "BAD" else "exact done"
                 in plainResult (Just (withProof (asGoal sp) proof (asStart sp))) Nothing ""
              script run = emptyScript
                { scDefault = Just . Scripted $ \job -> case jKind job of
                    KWorker sp _ -> pure (Right (OutWorker (workerOut sp)))
                    _ -> Right <$> run job
                }
              onRoleEv r k v = atomicModifyIORef' roleEvs (\xs -> (xs ++ [(r, k, v)], ()))
          (inner, _) <- simOrchestrator attemptKey emptyScript
          let senv = SearchEnv inner keyLean (AxiomPolicy standardAxioms False) root "F.lean" (\_ -> pure ()) Nothing Nothing
              genv = GraphEnv senv (\run -> simFor (script run) run) ask' (\_ -> pure ()) (\_ _ -> pure ()) onRoleEv
          res <-
            if useGate
              then runGraphWithGate (Just gate) defaultGraphConfig genv oneRoot
              else runGraph defaultGraphConfig genv oneRoot
          rep <- either (fail . T.unpack) pure res
          (rep,,,) <$> readIORef gatedRoles <*> readIORef askedRoles <*> readIORef roleEvs

    (repOff, gatedOff, askedOff, evsOff) <- runWith False
    grClosedRoots repOff `shouldBe` 1
    gatedOff `shouldBe` []
    askedOff `shouldBe` [Planner, Verifier]
    [k | (_, k, _) <- evsOff, k == "atc_gate_test"] `shouldBe` []

    (repOn, gatedOn, askedOn, evsOn) <- runWith True
    grClosedRoots repOn `shouldBe` 1
    gatedOn `shouldBe` [Planner, Verifier]
    askedOn `shouldBe` [Planner, Verifier]
    [(r, k) | (r, k, _) <- evsOn, k == "atc_gate_test"] `shouldBe` [(Planner, "atc_gate_test"), (Verifier, "atc_gate_test")]

  it "mineRunWithGate invokes the gate on Judge calls without breaking mineRun" $ do
    let runMineWith :: Bool -> IO (MineReport, [Role], [Text])
        runMineWith useGate = withSystemTempDirectory "mine-gate" $ \tmp -> do
          let home = tmp </> "home"
              root = tmp </> "proj"
          createDirectoryIfMissing True home
          createDirectoryIfMissing True root
          ts <- either (fail . T.unpack) pure =<< loadTemplates home
          gatedRoles <- newIORef ([] :: [Role])
          let gate :: AskGate
              gate role msgs rawAsk spend' ev' = do
                atomicModifyIORef' gatedRoles (\xs -> (xs ++ [role], ()))
                res <- rawAsk msgs
                case res of
                  Right (_, d) -> spend' d >> ev' "atc_gate_test" (object ["role" .= roleName role])
                  Left _ -> pure ()
                pure res
              judgeVerdict = "{\"mistake\": \"it guessed\", \"lesson\": \"Check the type of `Nat.add_comm` before using it.\", \"confidence\": 0.9, \"tell_yourself\": \"Look up the lemma first. Then use it.\"}"
              askJudge _ _ = pure (Right (judgeVerdict, 0.01))
          RL.withRunlog (RL.runlogPath home) $ \rl -> do
            let env = MineEnv
                  { meRunlog = rl, meNow = 100, meFisherHome = home, meRoot = root, meProjectKey = RL.projectKeyOf root
                  , meJudge = Just askJudge, meRunCap = 0.25, meDayCap = 2.0, meCallCap = 20, meJudgeTimeout = 90, meJudgeBudget = 300
                  , meLimits = defaultLimits, meTemplates = ts, meWarn = const (pure ()) }
                mkRun rid kind parent t = RL.NewRun
                  { RL.nrId = rid, RL.nrKind = kind, RL.nrParent = parent, RL.nrProject = Just root, RL.nrProver = Just "lean"
                  , RL.nrBackend = Nothing, RL.nrModel = Nothing, RL.nrTier = Nothing, RL.nrWorkflow = Nothing, RL.nrArgv = [], RL.nrStartedAt = t
                  , RL.nrRawDir = Nothing, RL.nrCapture = RL.Full }
            RL.startRun rl (mkRun "s1" RL.SearchRun Nothing 10)
            RL.startRun rl (mkRun "s1-1" RL.SearchAttempt (Just "s1") 11)
            RL.event rl "s1-1" 0 "attempt" (object ["goal" .= ("g" :: Text), "shape" .= ("arith" :: Text), "backend" .= ("fisher" :: Text)])
            RL.event rl "s1-1" 1 "message" (object ["role" .= ("assistant" :: Text), "text" .= ("trying omega" :: Text)])
            RL.endRun rl "s1-1" (RL.RunEnd 20 Nothing "failed" Nothing Nothing Nothing Nothing)
            RL.event rl "s1" 5 "finished" (object ["attempt" .= (1 :: Int), "goal" .= ("g" :: Text), "outcome" .= ("exit 1" :: Text)])
            rep <-
              if useGate
                then mineRunWithGate (Just gate) env "s1" False
                else mineRun env "s1" False
            evs <- RL.runEvents rl "s1"
            (rep,,[k | (_, _, k, _) <- evs, k == "atc_gate_test"]) <$> readIORef gatedRoles

    (repOff, gatedOff, evsOff) <- runMineWith False
    mrJudged repOff `shouldBe` 1
    gatedOff `shouldBe` []
    evsOff `shouldBe` []

    (repOn, gatedOn, evsOn) <- runMineWith True
    mrJudged repOn `shouldBe` 1
    gatedOn `shouldBe` [Judge]
    evsOn `shouldBe` ["atc_gate_test"]
