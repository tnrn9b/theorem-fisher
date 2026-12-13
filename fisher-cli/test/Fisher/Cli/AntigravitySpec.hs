module Fisher.Cli.AntigravitySpec (spec) where

import Data.Aeson (Value (..))
import qualified Data.Aeson as A
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.Antigravity
import Fisher.Search.Headless (headlessArgv)

spec :: Spec
spec = describe "Fisher.Cli.Antigravity" $ do
  it "embeds the bundled theorem-fisher plugin files including manifest, MCP config, rules, and skills" $ do
    let paths = map fst bundledPluginFiles
    paths `shouldContain` ["plugin.json"]
    paths `shouldContain` ["mcp_config.json"]
    paths `shouldContain` ["rules/AGENTS.md"]
    paths `shouldContain` ["skills/lean-proof-forensics/SKILL.md"]
    paths `shouldContain` ["skills/fisher-proof-search/SKILL.md"]
    paths `shouldContain` ["skills/fisher-autoformalize/SKILL.md"]

  it "installs, reports status, and uninstalls the plugin cleanly with resolved fisher-lean MCP command" $ do
    withSystemTempDirectory "fisher-agy-plugin-test" $ \dir -> do
      let fisherHome = dir </> "fisher-home"
          dest = dir </> "plugins" </> "theorem-fisher"

      -- Status before install
      st0 <- antigravityStatusLines fisherHome dest
      T.unlines st0 `shouldSatisfy` T.isInfixOf "Plugin installed:          no"

      -- Install
      n <- installAntigravityPlugin dest "/usr/local/bin/fisher"
      n `shouldSatisfy` (>= 6)
      doesFileExist (dest </> "plugin.json") `shouldReturn` True
      doesFileExist (dest </> "mcp_config.json") `shouldReturn` True
      doesFileExist (dest </> "rules" </> "AGENTS.md") `shouldReturn` True
      doesFileExist (dest </> "skills" </> "lean-proof-forensics" </> "SKILL.md") `shouldReturn` True

      -- Verify MCP JSON points to the resolved fisher executable + lean-mcp
      mcp <- either fail pure =<< (A.eitherDecodeFileStrict (dest </> "mcp_config.json") :: IO (Either String Value))
      case mcp of
        Object o
          | Just (Object servers) <- KM.lookup "mcpServers" o
          , Just (Object fl) <- KM.lookup "fisher-lean" servers -> do
              KM.lookup "command" fl `shouldBe` Just (String "/usr/local/bin/fisher")
              KM.lookup "args" fl `shouldBe` Just (A.toJSON (["lean-mcp"] :: [T.Text]))
        other -> expectationFailure ("unexpected mcp_config.json: " <> show other)

      -- Status after install
      st1 <- antigravityStatusLines fisherHome dest
      T.unlines st1 `shouldSatisfy` T.isInfixOf "Plugin installed:          yes"
      T.unlines st1 `shouldSatisfy` T.isInfixOf "fisher-lean MCP config:    present"

      -- Uninstall
      uninstallAntigravityPlugin dest `shouldReturn` True
      doesDirectoryExist dest `shouldReturn` False
      uninstallAntigravityPlugin dest `shouldReturn` False

  it "converts interactive antigravity argv to headless stream-json form" $ do
    headlessArgv "antigravity" ["agy", "--dangerously-skip-permissions", "--add-dir", "/tmp/ws", "-i", "base"] "extra" 20
      `shouldBe` Right ["agy", "--dangerously-skip-permissions", "--add-dir", "/tmp/ws", "-p", "base extra", "--output-format", "stream-json"]
