-- | Tests for @fisher chat@ loop-hygiene flag parsing and precedence
-- ('resolveLoopHygiene': CLI > FISHER_LOOP_HYGIENE > config.yaml > False).
module Fisher.Cli.AgentChatSpec (spec) where

import Test.Hspec

import Fisher.Cli.AgentChat
import Fisher.Py.Value (PyVal (..))

cfgWith :: PyVal -> PyVal
cfgWith v = PDict [("fisher", PDict [("loop_hygiene", v)])]

spec :: Spec
spec = describe "Fisher.Cli.AgentChat loop hygiene" $ do
  it "resolveLoopHygiene follows CLI > FISHER_LOOP_HYGIENE > config.yaml > False precedence and fisher chat parses --loop-hygiene / --no-loop-hygiene" $ do
    -- Default ChatOptions keeps coLoopHygiene = Nothing (preserves upstream parity).
    coLoopHygiene defaultChatOptions `shouldBe` Nothing

    -- parseQueryArgs handles --loop-hygiene and --no-loop-hygiene (last flag wins).
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["-q", "hello"]) `shouldBe` Right Nothing
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["--loop-hygiene", "-q", "hello"]) `shouldBe` Right (Just True)
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["--no-loop-hygiene", "-q", "hello"]) `shouldBe` Right (Just False)
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["--loop-hygiene", "--no-loop-hygiene"]) `shouldBe` Right (Just False)
    fmap (coLoopHygiene . qaOpts) (parseQueryArgs ["--no-loop-hygiene", "--loop-hygiene"]) `shouldBe` Right (Just True)

    -- Default fallback is False.
    resolveLoopHygiene Nothing Nothing (PDict []) `shouldBe` False

    -- config.yaml fisher.loop_hygiene
    resolveLoopHygiene Nothing Nothing (cfgWith (PBool True)) `shouldBe` True
    resolveLoopHygiene Nothing Nothing (cfgWith (PBool False)) `shouldBe` False
    resolveLoopHygiene Nothing Nothing (cfgWith (PStr "true")) `shouldBe` False

    -- FISHER_LOOP_HYGIENE env var overrides config.yaml (trimmed, case-insensitive).
    resolveLoopHygiene Nothing (Just "1") (cfgWith (PBool False)) `shouldBe` True
    resolveLoopHygiene Nothing (Just " true ") (cfgWith (PBool False)) `shouldBe` True
    resolveLoopHygiene Nothing (Just "YES") (cfgWith (PBool False)) `shouldBe` True
    resolveLoopHygiene Nothing (Just "0") (cfgWith (PBool True)) `shouldBe` False
    resolveLoopHygiene Nothing (Just "False") (cfgWith (PBool True)) `shouldBe` False
    resolveLoopHygiene Nothing (Just " no ") (cfgWith (PBool True)) `shouldBe` False

    -- Unrecognized or blank env var falls through to config.yaml.
    resolveLoopHygiene Nothing (Just "") (cfgWith (PBool True)) `shouldBe` True
    resolveLoopHygiene Nothing (Just "maybe") (cfgWith (PBool True)) `shouldBe` True
    resolveLoopHygiene Nothing (Just "maybe") (PDict []) `shouldBe` False

    -- Explicit CLI flag overrides both env var and config.yaml.
    resolveLoopHygiene (Just True) (Just "0") (cfgWith (PBool False)) `shouldBe` True
    resolveLoopHygiene (Just False) (Just "1") (cfgWith (PBool True)) `shouldBe` False
