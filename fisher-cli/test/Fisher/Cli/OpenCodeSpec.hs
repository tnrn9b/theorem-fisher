module Fisher.Cli.OpenCodeSpec (spec) where

import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.OpenCode
import Fisher.Search.Headless (headlessArgv)

spec :: Spec
spec = describe "Fisher.Cli.OpenCode" $ do
  it "embeds the bundled theorem-fisher OpenCode config, rules, skills, and commands" $ do
    let paths = map fst bundledPluginFiles
    paths `shouldContain` ["opencode.json"]
    paths `shouldContain` ["AGENTS.md"]
    paths `shouldContain` ["README.md"]
    paths `shouldContain` ["skills/lean-proof-forensics/SKILL.md"]
    paths `shouldContain` ["skills/fisher-proof-search/SKILL.md"]
    paths `shouldContain` ["skills/fisher-autoformalize/SKILL.md"]
    paths `shouldContain` ["commands/fisher-forensics.md"]
    paths `shouldContain` ["commands/fisher-search.md"]
    paths `shouldContain` ["commands/fisher-autoformalize.md"]

  it "installs skills/commands, merges mcp.fisher-lean without clobbering existing user config, and uninstalls cleanly" $ do
    withSystemTempDirectory "fisher-opencode-cli-test" $ \dir -> do
      let fisherHome = dir </> "fisher-home"
          assetsDir = dir </> "opencode"
          cfgPath = assetsDir </> "opencode.json"

      -- Pre-populate an existing user opencode.json with custom settings & another MCP server
      createDirectoryIfMissing True assetsDir
      BL.writeFile
        cfgPath
        ( encode $
            object
              [ "model" .= ("anthropic/claude-sonnet-4-6" :: T.Text)
              , "theme" .= ("opencode" :: T.Text)
              , "mcp"
                  .= object
                    [ "existing-server"
                        .= object
                          [ "type" .= ("local" :: T.Text)
                          , "command" .= (["npx", "-y", "example-mcp"] :: [T.Text])
                          , "enabled" .= True
                          ]
                    ]
              ]
        )

      -- Status before install
      st0 <- opencodeStatusLines fisherHome assetsDir cfgPath
      T.unlines st0 `shouldSatisfy` T.isInfixOf "fisher-lean MCP config:      missing"
      T.unlines st0 `shouldSatisfy` T.isInfixOf "Integration installed:       no"

      -- Install
      res <- installOpenCodePlugin assetsDir cfgPath "/usr/local/bin/fisher"
      case res of
        Left err -> expectationFailure ("install failed: " <> T.unpack err)
        Right n -> n `shouldSatisfy` (>= 7)

      doesFileExist (assetsDir </> "skills" </> "lean-proof-forensics" </> "SKILL.md") `shouldReturn` True
      doesFileExist (assetsDir </> "commands" </> "fisher-forensics.md") `shouldReturn` True

      -- Verify opencode.json kept existing keys and added mcp.fisher-lean in OpenCode's exact format
      merged <- either fail pure =<< (A.eitherDecodeFileStrict cfgPath :: IO (Either String Value))
      case merged of
        Object o
          | Just (Object mcp) <- KM.lookup "mcp" o
          , Just (Object fl) <- KM.lookup "fisher-lean" mcp -> do
              KM.lookup "model" o `shouldBe` Just (String "anthropic/claude-sonnet-4-6")
              KM.lookup "theme" o `shouldBe` Just (String "opencode")
              KM.member "existing-server" mcp `shouldBe` True
              KM.lookup "type" fl `shouldBe` Just (String "local")
              KM.lookup "enabled" fl `shouldBe` Just (Bool True)
              KM.lookup "command" fl `shouldBe` Just (A.toJSON (["/usr/local/bin/fisher", "lean-mcp"] :: [T.Text]))
        other -> expectationFailure ("unexpected merged opencode.json: " <> show other)

      -- Status after install
      st1 <- opencodeStatusLines fisherHome assetsDir cfgPath
      T.unlines st1 `shouldSatisfy` T.isInfixOf "Installed skills:            9/9"
      T.unlines st1 `shouldSatisfy` T.isInfixOf "Installed slash commands:    3/3"
      T.unlines st1 `shouldSatisfy` T.isInfixOf "fisher-lean MCP config:      present"
      T.unlines st1 `shouldSatisfy` T.isInfixOf "Integration installed:       yes"

      -- Uninstall removes only Theorem Fisher assets and mcp.fisher-lean, preserving user's settings
      uninstallOpenCodePlugin assetsDir cfgPath `shouldReturn` True
      doesDirectoryExist (assetsDir </> "skills" </> "lean-proof-forensics") `shouldReturn` False
      doesFileExist (assetsDir </> "commands" </> "fisher-forensics.md") `shouldReturn` False

      after <- either fail pure =<< (A.eitherDecodeFileStrict cfgPath :: IO (Either String Value))
      case after of
        Object o
          | Just (Object mcp) <- KM.lookup "mcp" o -> do
              KM.lookup "model" o `shouldBe` Just (String "anthropic/claude-sonnet-4-6")
              KM.member "existing-server" mcp `shouldBe` True
              KM.member "fisher-lean" mcp `shouldBe` False
        other -> expectationFailure ("unexpected opencode.json after uninstall: " <> show other)

      -- Second uninstall is a no-op
      uninstallOpenCodePlugin assetsDir cfgPath `shouldReturn` False

  it "converts interactive opencode argv to headless run --format json form" $ do
    headlessArgv "opencode" ["opencode", "--model", "anthropic/claude-sonnet-4-6", "--prompt", "base"] "extra" 20
      `shouldBe` Right ["opencode", "run", "--format", "json", "--model", "anthropic/claude-sonnet-4-6", "base extra"]

  it "parses fisher opencode status, install, and uninstall CLI arguments" $ do
    let parse args = execParserPure defaultPrefs (info opencodeParser mempty) args
    case parse ["status", "--project"] of
      Success (OpenCodeStatus True Nothing) -> pure ()
      other -> expectationFailure ("unexpected status parse: " <> show other)
    case parse ["install", "--project", "--use-backend", "--dest", "/tmp/oc"] of
      Success (OpenCodeInstall opts) -> do
        oioProject opts `shouldBe` True
        oioUseBackend opts `shouldBe` True
        oioDest opts `shouldBe` Just "/tmp/oc"
      other -> expectationFailure ("unexpected install parse: " <> show other)
    case parse ["uninstall", "--dest", "/tmp/oc"] of
      Success (OpenCodeUninstall opts) -> do
        ouoProject opts `shouldBe` False
        ouoDest opts `shouldBe` Just "/tmp/oc"
      other -> expectationFailure ("unexpected uninstall parse: " <> show other)
