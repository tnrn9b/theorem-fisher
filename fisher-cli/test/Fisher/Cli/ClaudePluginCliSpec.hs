module Fisher.Cli.ClaudePluginCliSpec (spec) where

import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Vector as V
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Directory (createDirectoryIfMissing, doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.Claude

spec :: Spec
spec = describe "Fisher.Cli.Claude" $ do
  it "embeds the bundled theorem-fisher Claude Code plugin files (manifest, MCP, README, skills, commands)" $ do
    let paths = map fst bundledPluginFiles
    paths `shouldContain` [".claude-plugin/plugin.json"]
    paths `shouldContain` [".mcp.json"]
    paths `shouldContain` ["README.md"]
    paths `shouldContain` ["skills/lean-proof-forensics/SKILL.md"]
    paths `shouldContain` ["skills/fisher-proof-search/SKILL.md"]
    paths `shouldContain` ["skills/fisher-autoformalize/SKILL.md"]
    paths `shouldContain` ["commands/forensics.md"]
    paths `shouldContain` ["commands/search.md"]
    paths `shouldContain` ["commands/autoformalize.md"]

  it "stages a self-contained Claude marketplace with resolved fisher-lean MCP command, reports status, and removes cleanly" $ do
    withSystemTempDirectory "fisher-claude-plugin-test" $ \dir -> do
      let userHome = dir </> "home"
          fisherHome = dir </> "fisher-home"
          dest = defaultMarketplaceDir fisherHome

      -- Status before staging or installation
      st0 <- claudeStatusLines userHome fisherHome dest
      T.unlines st0 `shouldSatisfy` T.isInfixOf "Staged plugin files:         no"
      T.unlines st0 `shouldSatisfy` T.isInfixOf "Claude plugin installed:     no"

      -- Stage marketplace + plugin
      n <- stageClaudeMarketplace dest "/usr/local/bin/fisher"
      n `shouldSatisfy` (>= 10)
      doesFileExist (dest </> ".claude-plugin" </> "marketplace.json") `shouldReturn` True
      doesFileExist (dest </> "theorem-fisher" </> ".claude-plugin" </> "plugin.json") `shouldReturn` True
      doesFileExist (dest </> "theorem-fisher" </> ".mcp.json") `shouldReturn` True
      doesFileExist (dest </> "theorem-fisher" </> "commands" </> "forensics.md") `shouldReturn` True
      doesFileExist (dest </> "theorem-fisher" </> "skills" </> "lean-proof-forensics" </> "SKILL.md") `shouldReturn` True

      -- Verify marketplace.json points at ./theorem-fisher
      mkt <- either fail pure =<< (A.eitherDecodeFileStrict (dest </> ".claude-plugin" </> "marketplace.json") :: IO (Either String Value))
      case mkt of
        Object o
          | Just (String name) <- KM.lookup "name" o
          , Just (Array ps) <- KM.lookup "plugins" o
          , [Object p0] <- V.toList ps -> do
              name `shouldBe` "theorem-fisher"
              KM.lookup "name" p0 `shouldBe` Just (String "theorem-fisher")
              KM.lookup "source" p0 `shouldBe` Just (String "./theorem-fisher")
        other -> expectationFailure ("unexpected marketplace.json: " <> show other)

      -- Verify .mcp.json points at the resolved fisher executable + lean-mcp
      mcp <- either fail pure =<< (A.eitherDecodeFileStrict (dest </> "theorem-fisher" </> ".mcp.json") :: IO (Either String Value))
      case mcp of
        Object o
          | Just (Object servers) <- KM.lookup "mcpServers" o
          , Just (Object fl) <- KM.lookup "fisher-lean" servers -> do
              KM.lookup "command" fl `shouldBe` Just (String "/usr/local/bin/fisher")
              KM.lookup "args" fl `shouldBe` Just (A.toJSON (["lean-mcp"] :: [T.Text]))
        other -> expectationFailure ("unexpected .mcp.json: " <> show other)

      -- Status after staging (before Claude Code install registry entry)
      st1 <- claudeStatusLines userHome fisherHome dest
      T.unlines st1 `shouldSatisfy` T.isInfixOf "Staged plugin files:         yes"
      T.unlines st1 `shouldSatisfy` T.isInfixOf "fisher-lean MCP config:      present"
      T.unlines st1 `shouldSatisfy` T.isInfixOf "Claude plugin installed:     no"

      -- Simulate Claude Code installed_plugins.json entry pointing to an existing cache path
      let cachePath = userHome </> ".claude" </> "plugins" </> "cache" </> "theorem-fisher" </> "theorem-fisher" </> "0.2.0"
      createDirectoryIfMissing True cachePath
      let regPath = userHome </> ".claude" </> "plugins" </> "installed_plugins.json"
      createDirectoryIfMissing True (userHome </> ".claude" </> "plugins")
      BL.writeFile
        regPath
        ( encode $
            object
              [ "version" .= (2 :: Int)
              , "plugins"
                  .= object
                    [ "theorem-fisher@theorem-fisher"
                        .= [ object
                               [ "scope" .= ("user" :: T.Text)
                               , "installPath" .= cachePath
                               , "version" .= ("0.2.0" :: T.Text)
                               ]
                           ]
                    ]
              ]
        )

      findInstalledClaudePlugin userHome `shouldReturn` Just cachePath
      st2 <- claudeStatusLines userHome fisherHome dest
      T.unlines st2 `shouldSatisfy` T.isInfixOf ("Claude plugin installed:     yes (" <> T.pack cachePath <> ")")

      -- Remove staged marketplace
      removeStagedMarketplace dest `shouldReturn` True
      doesDirectoryExist dest `shouldReturn` False
      removeStagedMarketplace dest `shouldReturn` False

  it "parses fisher claude status, install, and uninstall CLI arguments" $ do
    let parse args = execParserPure defaultPrefs (info claudeParser mempty) args
    case parse ["status"] of
      Success (ClaudeStatus Nothing) -> pure ()
      other -> expectationFailure ("unexpected status parse: " <> show other)
    case parse ["install", "--scope", "project", "--use-backend", "--no-register", "--dest", "/tmp/m"] of
      Success (ClaudeInstall opts) -> do
        cioScope opts `shouldBe` "project"
        cioUseBackend opts `shouldBe` True
        cioNoRegister opts `shouldBe` True
        cioDest opts `shouldBe` Just "/tmp/m"
      other -> expectationFailure ("unexpected install parse: " <> show other)
    case parse ["uninstall", "-s", "local", "--no-register"] of
      Success (ClaudeUninstall opts) -> do
        cuoScope opts `shouldBe` "local"
        cuoNoRegister opts `shouldBe` True
        cuoDest opts `shouldBe` Nothing
      other -> expectationFailure ("unexpected uninstall parse: " <> show other)
    case parse ["install", "--scope", "invalid"] of
      Failure _ -> pure ()
      other -> expectationFailure ("expected failure for invalid scope, got: " <> show other)
