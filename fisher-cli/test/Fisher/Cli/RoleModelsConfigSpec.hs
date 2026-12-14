module Fisher.Cli.RoleModelsConfigSpec (spec) where

import Data.Aeson (object, (.=))
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import Test.Hspec

import Fisher.Cli.Search (RunArgs (..), defaultRunArgs, nativeSearchDefaults, resolveRoleModel, searchRoleModelsConfig)
import Fisher.Role (Role (..))

spec :: Spec
spec = describe "Persistent fisher.search.roles.* model configuration" $ do
  it "parses orchestration and execution role models from config.yaml, ignoring blanks" $ do
    let cfg =
          object
            [ "fisher"
                .= object
                  [ "search"
                      .= object
                        [ "roles"
                            .= object
                              [ "planner" .= ("anthropic/claude-opus-4.6" :: T.Text)
                              , "coordinator" .= ("anthropic/claude-opus-4.6" :: T.Text)
                              , "worker" .= ("anthropic/claude-sonnet-4.5" :: T.Text)
                              , "verifier" .= ("   " :: T.Text)
                              ]
                        ]
                  ]
            ]
        parsed = searchRoleModelsConfig cfg
    Map.lookup Planner parsed `shouldBe` Just "anthropic/claude-opus-4.6"
    Map.lookup Coordinator parsed `shouldBe` Just "anthropic/claude-opus-4.6"
    Map.lookup Worker parsed `shouldBe` Just "anthropic/claude-sonnet-4.5"
    Map.lookup Verifier parsed `shouldBe` Nothing

  it "merges config defaults in nativeSearchDefaults with CLI flags taking precedence and --tiers overriding saved worker" $ do
    let cfg =
          object
            [ "fisher"
                .= object
                  [ "search"
                      .= object
                        [ "roles"
                            .= object
                              [ "planner" .= ("cfg/planner" :: T.Text)
                              , "worker" .= ("cfg/worker" :: T.Text)
                              , "verifier" .= ("cfg/verifier" :: T.Text)
                              ]
                        ]
                  ]
            ]
        -- 1. Config defaults apply when no CLI flags are passed
        ra1 = nativeSearchDefaults cfg [] defaultRunArgs
    resolveRoleModel (raRoleModels ra1) [] Nothing "fallback/m" Planner `shouldBe` "cfg/planner"
    resolveRoleModel (raRoleModels ra1) [] Nothing "fallback/m" Worker `shouldBe` "cfg/worker"
    resolveRoleModel (raRoleModels ra1) [] Nothing "fallback/m" Verifier `shouldBe` "cfg/verifier"

    -- 2. Explicit CLI --worker-model overrides config.yaml
    let ra2 = nativeSearchDefaults cfg [] defaultRunArgs {raRoleModels = Map.singleton Worker "cli/worker"}
    resolveRoleModel (raRoleModels ra2) [] Nothing "fallback/m" Worker `shouldBe` "cli/worker"
    resolveRoleModel (raRoleModels ra2) [] Nothing "fallback/m" Planner `shouldBe` "cfg/planner"

    -- 3. Explicit CLI --tiers suppresses saved worker role so tiering works cleanly
    let ra3 = nativeSearchDefaults cfg [] defaultRunArgs {raTiers = Just ["tier/cheap", "tier/strong"]}
    Map.lookup Worker (raRoleModels ra3) `shouldBe` Nothing
    resolveRoleModel (raRoleModels ra3) ["tier/cheap", "tier/strong"] Nothing "fallback/m" Worker `shouldBe` "tier/cheap"
    resolveRoleModel (raRoleModels ra3) ["tier/cheap", "tier/strong"] Nothing "fallback/m" Planner `shouldBe` "cfg/planner"
