module Fisher.OpenCodeBackendSpec (spec) where

import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist)
import System.FilePath (searchPathSeparator, (</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Posix.Files (setFileMode)
import Test.Hspec

import Fisher.A2Fixture
import Fisher.Golden
import Fisher.Workflow.Handoff
import Fisher.Workflow.Plan
import Fisher.Workflow.Settings
import Fisher.Workflow.Types (WorkflowError, errorMessage)

spec :: Spec
spec = describe "the opencode backend" $ do
  it "accepts opencode and open-code aliases while keeping upstream supportedBackends unchanged" $ do
    map normalizeBackendName ["opencode", "OpenCode", "open-code", "open_code"]
      `shouldBe` replicate 4 (Right OpenCode)
    backendName OpenCode `shouldBe` "opencode"
    normalizeBackendName (backendName OpenCode) `shouldBe` Right OpenCode
    map backendName supportedBackends `shouldBe` ["claude-code", "codex"]

  it "plans /prove on opencode, stages OPENCODE_CONFIG_DIR/opencode.json/AGENTS.md/skills, preserves real HOME, and supports --print" $
    planProveOpenCode Nothing $ \root base r -> do
      p <- either (fail . show) pure r
      let ctx = wpContext p
          req = wpRequest p
          argv = hrArgv req
          ocDir = root </> "fisher-home" </> "autoformalize" </> "opencode" </> "managed" </> "opencode-config"
          cfgPath = ocDir </> "opencode.json"
      mcBackend ctx `shouldBe` "opencode"
      -- Real HOME must be preserved so opencode keeps its native provider auth
      Map.lookup "HOME" (hrEnv req) `shouldBe` Map.lookup "HOME" base
      Map.lookup "FISHER_AUTOFORMALIZE_BACKEND" (hrEnv req) `shouldBe` Just "opencode"
      Map.lookup "OPENCODE_CONFIG_DIR" (hrEnv req) `shouldBe` Just ocDir
      Map.lookup "OPENCODE_CONFIG" (hrEnv req) `shouldBe` Just cfgPath

      -- Interactive argv uses --prompt
      argv !! (length argv - 2) `shouldBe` "--prompt"

      -- Staged OpenCode files exist and follow OpenCode's schema
      doesFileExist cfgPath `shouldReturn` True
      doesFileExist (ocDir </> "AGENTS.md") `shouldReturn` True
      doesFileExist (ocDir </> "skills" </> "lean4" </> "SKILL.md") `shouldReturn` True

      cfgVal <- either fail pure =<< (A.eitherDecodeFileStrict cfgPath :: IO (Either String Value))
      case cfgVal of
        Object o
          | Just (Object mcp) <- KM.lookup "mcp" o
          , Just (Object leanSrv) <- KM.lookup "lean-lsp" mcp -> do
              KM.lookup "type" leanSrv `shouldBe` Just (String "local")
              KM.lookup "enabled" leanSrv `shouldBe` Just (Bool True)
              KM.member "command" leanSrv `shouldBe` True
              KM.member "environment" leanSrv `shouldBe` True
              KM.member "instructions" o `shouldBe` True
        other -> expectationFailure ("expected opencode.json with mcp.lean-lsp, got " <> show other)

      rulesTxt <- TIO.readFile (ocDir </> "AGENTS.md")
      rulesTxt `shouldSatisfy` T.isInfixOf "Fisher-Managed Workflow (OpenCode)"
      rulesTxt `shouldSatisfy` T.isInfixOf "/lean4:prove Main.lean"

      -- Headless printArgv turns [exe, --prompt, prompt] into [exe, run, prompt]
      case printArgv "opencode" argv of
        Left e -> expectationFailure ("printArgv failed: " <> T.unpack e)
        Right pArgv -> do
          pArgv !! 1 `shouldBe` "run"
          last pArgv `shouldBe` last argv
          pArgv `shouldNotContain` ["--prompt"]

  it "passes --model when configured and preserves it under printArgv" $
    planProveOpenCode (Just "anthropic/claude-sonnet-4-6") $ \_ _ r -> do
      p <- either (fail . show) pure r
      let argv = hrArgv (wpRequest p)
      argv `shouldSatisfy` elem "--model"
      argv `shouldSatisfy` elem "anthropic/claude-sonnet-4-6"
      case printArgv "opencode" argv of
        Left e -> expectationFailure ("printArgv failed: " <> T.unpack e)
        Right pArgv -> do
          pArgv !! 1 `shouldBe` "run"
          pArgv `shouldSatisfy` elem "--model"
          pArgv `shouldSatisfy` elem "anthropic/claude-sonnet-4-6"

  it "fails cleanly when opencode is not on PATH" $ do
    cases <- goldenCases "test/golden/a2/workflow-plans.json"
    file <- either fail pure =<< (A.eitherDecodeFileStrict "test/golden/a2/workflow-plans.json" :: IO (Either String Value))
    let c = head [x | x <- cases, textField "name" x == "claude-prove-prewarmed"]
    withSystemTempDirectory "fisher-opencode-missing" $ \d -> do
      root <- canonicalizePath d
      base0 <- setupCase root (field "extras" c)
      let cfg = object ["fisher" .= object ["autoformalize" .= object ["backend" .= ("opencode" :: T.Text)]]]
          li = LaunchInputs (machineFor file (root </> "fisher-home")) cfg base0 False (const (pure Nothing)) (Just (root </> "project")) Nothing
      r <- withProcessEnv base0 (resolveWorkflowRequest li "/prove Main.lean")
      case r of
        Left e -> errorMessage e `shouldSatisfy` T.isInfixOf "OpenCode CLI"
        Right _ -> expectationFailure "expected error when opencode is missing from PATH"

  it "resolves /chat on the opencode backend" $ do
    file <- either fail pure =<< (A.eitherDecodeFileStrict "test/golden/a2/workflow-plans.json" :: IO (Either String Value))
    withSystemTempDirectory "fisher-opencode-chat" $ \d -> do
      root <- canonicalizePath d
      base0 <- setupCase root (object [])
      base <- withFakeOpenCode root base0
      let cfg = object ["fisher" .= object ["autoformalize" .= object ["backend" .= ("open-code" :: T.Text)]]]
          li = LaunchInputs (machineFor file (root </> "fisher-home")) cfg base False (const (pure Nothing)) (Just root) Nothing
      r <- withProcessEnv base (resolveChatRequest li "help me prove a lemma")
      cp <- either (fail . show) pure r
      cpBackend cp `shouldBe` "opencode"
      hrArgv (cpRequest cp) `shouldSatisfy` elem "--prompt"
      last (hrArgv (cpRequest cp)) `shouldSatisfy` T.isInfixOf "OpenCode"

withFakeOpenCode :: FilePath -> Map.Map String String -> IO (Map.Map String String)
withFakeOpenCode root base = do
  let binDir = root </> "opencode-bin"
      fakeOc = binDir </> "opencode"
  createDirectoryIfMissing True binDir
  TIO.writeFile fakeOc "#!/bin/sh\nexit 0\n"
  setFileMode fakeOc 0o755
  let oldPath = Map.findWithDefault "" "PATH" base
  pure (Map.insert "PATH" (binDir <> [searchPathSeparator] <> oldPath) base)

planProveOpenCode :: Maybe T.Text -> (FilePath -> Map.Map String String -> Either WorkflowError WorkflowPlan -> IO ()) -> IO ()
planProveOpenCode mModel k = do
  cases <- goldenCases "test/golden/a2/workflow-plans.json"
  file <- either fail pure =<< (A.eitherDecodeFileStrict "test/golden/a2/workflow-plans.json" :: IO (Either String Value))
  let c = head [x | x <- cases, textField "name" x == "claude-prove-prewarmed"]
  withSystemTempDirectory "fisher-opencode" $ \d -> do
    root <- canonicalizePath d
    base0 <- setupCase root (field "extras" c)
    base <- withFakeOpenCode root base0
    let afObj =
          object $
            ["backend" .= ("opencode" :: T.Text)]
              <> ["model" .= m | Just m <- [mModel]]
        cfg = object ["fisher" .= object ["autoformalize" .= afObj]]
        li = LaunchInputs (machineFor file (root </> "fisher-home")) cfg base False (const (pure Nothing)) (Just (root </> "project")) Nothing
    r <- withProcessEnv base (resolveWorkflowRequest li "/prove Main.lean")
    k root base r
