module Fisher.AntigravityBackendSpec (spec) where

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
spec = describe "the antigravity backend" $ do
  it "accepts antigravity and agy aliases while keeping upstream supportedBackends unchanged" $ do
    map normalizeBackendName ["antigravity", "Antigravity", "agy", "AGY"]
      `shouldBe` replicate 4 (Right Antigravity)
    backendName Antigravity `shouldBe` "antigravity"
    normalizeBackendName (backendName Antigravity) `shouldBe` Right Antigravity
    map backendName supportedBackends `shouldBe` ["claude-code", "codex"]

  it "plans /prove on agy, stages workspace plugin/MCP/rules/skills, preserves real HOME, and supports --print" $
    planProveAgy Nothing $ \root base r -> do
      p <- either (fail . show) pure r
      let ctx = wpContext p
          req = wpRequest p
          argv = hrArgv req
          agyWs = root </> "fisher-home" </> "autoformalize" </> "antigravity" </> "managed" </> "antigravity-ws"
          pluginDir = agyWs </> ".agents" </> "plugins" </> "fisher-workflow"
      mcBackend ctx `shouldBe` "antigravity"
      -- Real HOME must be preserved so agy keeps its native auth
      Map.lookup "HOME" (hrEnv req) `shouldBe` Map.lookup "HOME" base
      Map.lookup "FISHER_AUTOFORMALIZE_BACKEND" (hrEnv req) `shouldBe` Just "antigravity"

      -- Interactive argv uses --dangerously-skip-permissions, --add-dir, and -i
      argv `shouldSatisfy` elem "--dangerously-skip-permissions"
      argv `shouldSatisfy` elem "--add-dir"
      argv `shouldSatisfy` elem (T.pack agyWs)
      argv !! (length argv - 2) `shouldBe` "-i"

      -- Staged workspace plugin files exist and are valid
      doesFileExist (pluginDir </> "plugin.json") `shouldReturn` True
      doesFileExist (pluginDir </> "mcp_config.json") `shouldReturn` True
      doesFileExist (pluginDir </> "rules" </> "AGENTS.md") `shouldReturn` True
      doesFileExist (pluginDir </> "skills" </> "lean4" </> "SKILL.md") `shouldReturn` True

      mcp <- either fail pure =<< (A.eitherDecodeFileStrict (pluginDir </> "mcp_config.json") :: IO (Either String Value))
      case mcp of
        Object o | Just (Object s) <- KM.lookup "mcpServers" o ->
          KM.member "lean-lsp" s `shouldBe` True
        other -> expectationFailure ("expected mcpServers.lean-lsp, got " <> show other)

      rulesTxt <- TIO.readFile (pluginDir </> "rules" </> "AGENTS.md")
      rulesTxt `shouldSatisfy` T.isInfixOf "Fisher-Managed Workflow (Antigravity)"
      rulesTxt `shouldSatisfy` T.isInfixOf "/lean4:prove Main.lean"

      -- Headless printArgv swaps -i to -p
      case printArgv "antigravity" argv of
        Left e -> expectationFailure ("printArgv failed: " <> T.unpack e)
        Right pArgv -> do
          pArgv !! (length pArgv - 2) `shouldBe` "-p"
          last pArgv `shouldBe` last argv
          pArgv `shouldNotContain` ["-i"]

  it "passes --model when configured" $
    planProveAgy (Just "gemini-2.5-pro") $ \_ _ r -> do
      p <- either (fail . show) pure r
      let argv = hrArgv (wpRequest p)
      argv `shouldSatisfy` elem "--model"
      argv `shouldSatisfy` elem "gemini-2.5-pro"

  it "fails cleanly when agy is not on PATH" $ do
    cases <- goldenCases "test/golden/a2/workflow-plans.json"
    file <- either fail pure =<< (A.eitherDecodeFileStrict "test/golden/a2/workflow-plans.json" :: IO (Either String Value))
    let c = head [x | x <- cases, textField "name" x == "claude-prove-prewarmed"]
    withSystemTempDirectory "fisher-agy-missing" $ \d -> do
      root <- canonicalizePath d
      base0 <- setupCase root (field "extras" c)
      -- Restrict PATH to fixture bin (which has git/rg/uvx but not agy)
      let cfg = object ["fisher" .= object ["autoformalize" .= object ["backend" .= ("antigravity" :: T.Text)]]]
          li = LaunchInputs (machineFor file (root </> "fisher-home")) cfg base0 False (const (pure Nothing)) (Just (root </> "project")) Nothing
      r <- withProcessEnv base0 (resolveWorkflowRequest li "/prove Main.lean")
      case r of
        Left e -> errorMessage e `shouldSatisfy` T.isInfixOf "Antigravity CLI"
        Right _ -> expectationFailure "expected error when agy is missing from PATH"

  it "resolves /chat on the antigravity backend" $ do
    file <- either fail pure =<< (A.eitherDecodeFileStrict "test/golden/a2/workflow-plans.json" :: IO (Either String Value))
    withSystemTempDirectory "fisher-agy-chat" $ \d -> do
      root <- canonicalizePath d
      base0 <- setupCase root (object [])
      base <- withFakeAgy root base0
      let cfg = object ["fisher" .= object ["autoformalize" .= object ["backend" .= ("agy" :: T.Text)]]]
          li = LaunchInputs (machineFor file (root </> "fisher-home")) cfg base False (const (pure Nothing)) (Just root) Nothing
      r <- withProcessEnv base (resolveChatRequest li "help me prove a lemma")
      cp <- either (fail . show) pure r
      cpBackend cp `shouldBe` "antigravity"
      hrArgv (cpRequest cp) `shouldSatisfy` elem "--dangerously-skip-permissions"
      last (hrArgv (cpRequest cp)) `shouldSatisfy` T.isInfixOf "Antigravity"

withFakeAgy :: FilePath -> Map.Map String String -> IO (Map.Map String String)
withFakeAgy root base = do
  let binDir = root </> "agy-bin"
      fakeAgy = binDir </> "agy"
  createDirectoryIfMissing True binDir
  TIO.writeFile fakeAgy "#!/bin/sh\nexit 0\n"
  setFileMode fakeAgy 0o755
  let oldPath = Map.findWithDefault "" "PATH" base
  pure (Map.insert "PATH" (binDir <> [searchPathSeparator] <> oldPath) base)

planProveAgy :: Maybe T.Text -> (FilePath -> Map.Map String String -> Either WorkflowError WorkflowPlan -> IO ()) -> IO ()
planProveAgy mModel k = do
  cases <- goldenCases "test/golden/a2/workflow-plans.json"
  file <- either fail pure =<< (A.eitherDecodeFileStrict "test/golden/a2/workflow-plans.json" :: IO (Either String Value))
  let c = head [x | x <- cases, textField "name" x == "claude-prove-prewarmed"]
  withSystemTempDirectory "fisher-agy" $ \d -> do
    root <- canonicalizePath d
    base0 <- setupCase root (field "extras" c)
    base <- withFakeAgy root base0
    let afObj =
          object $
            ["backend" .= ("antigravity" :: T.Text)]
              <> ["model" .= m | Just m <- [mModel]]
        cfg = object ["fisher" .= object ["autoformalize" .= afObj]]
        li = LaunchInputs (machineFor file (root </> "fisher-home")) cfg base False (const (pure Nothing)) (Just (root </> "project")) Nothing
    r <- withProcessEnv base (resolveWorkflowRequest li "/prove Main.lean")
    k root base r
