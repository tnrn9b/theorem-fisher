-- | Tests for pure worker loop hygiene: canonical repeat-call breaker,
-- mutating tool classification, leaked tool-JSON guard, and guidance refresh.
module Fisher.Agent.HygieneSpec (spec) where

import qualified Data.Text as T
import Test.Hspec

import Fisher.Agent.Hygiene
import Fisher.Py.Value (PyVal (..))

spec :: Spec
spec = describe "Fisher.Agent.Hygiene" $ do
  it "canonicalCallKey sorts nested dict keys and strips cosmetic 'status' field" $ do
    let args1 =
          PDict
            [ ("b", PInt 2)
            , ("status", PStr "running")
            , ( "nested"
              , PDict
                  [ ("z", PBool True)
                  , ("status", PStr "ok")
                  , ("a", PList [PDict [("y", PInt 1), ("x", PInt 2), ("status", PStr "pending")]])
                  ]
              )
            , ("a", PStr "hello")
            ]
        args2 =
          PDict
            [ ("a", PStr "hello")
            , ( "nested"
              , PDict
                  [ ("a", PList [PDict [("x", PInt 2), ("y", PInt 1)]])
                  , ("z", PBool True)
                  ]
              )
            , ("b", PInt 2)
            ]
    canonicalizeArgs defaultCosmeticKeys args1 `shouldBe` canonicalizeArgs defaultCosmeticKeys args2
    canonicalCallKey defaultCosmeticKeys "lean_goal" args1
      `shouldBe` canonicalCallKey defaultCosmeticKeys "lean_goal" args2
    -- Different tool name or different non-cosmetic value produces distinct CallKey
    canonicalCallKey defaultCosmeticKeys "lean_goal" args1
      `shouldNotBe` canonicalCallKey defaultCosmeticKeys "read_file" args1
    let args3 = PDict [("a", PStr "world"), ("b", PInt 2)]
    canonicalCallKey defaultCosmeticKeys "lean_goal" args1
      `shouldNotBe` canonicalCallKey defaultCosmeticKeys "lean_goal" args3

  it "isMutatingTool classifies mutating vs read-only tools accurately" $ do
    let mutators =
          [ "write_file"
          , "patch"
          , "edit_file"
          , "apply_patch"
          , "Write"
          , "Edit"
          , "MultiEdit"
          , "terminal"
          , "shell"
          , "bash"
          , "execute_code"
          , "todo"
          , "memory"
          , "todo_write"
          , "memory-add"
          , "terminal.run"
          , "bash:exec"
          , "shell/v2"
          ]
        readOnly =
          [ "read_file"
          , "search_files"
          , "lean_goal"
          , "lean_diagnostic_messages"
          , "lean_local_search"
          , "lean_loogle"
          , "lean_leansearch"
          , "lean_verify"
          , "smt_check"
          , "web_search"
          , "web_fetch"
          , "recall"
          , "read_stored"
          , "write_something_unrelated"
          , "todonot"
          ]
    mapM_ (\t -> isMutatingTool t `shouldBe` True) mutators
    mapM_ (\t -> isMutatingTool t `shouldBe` False) readOnly

  it "RepeatBreaker intercepts 2nd identical non-mutating call after success, allows 1 retry after failure and intercepts 3rd, and resets on any mutating tool" $ do
    let goalArgs1 = PDict [("path", PStr "A.lean"), ("line", PInt 10), ("status", PStr "first")]
        goalArgs2 = PDict [("line", PInt 10), ("path", PStr "A.lean"), ("status", PStr "second")]
        rb0 = emptyRepeatBreaker

    -- 1st call: allowed, then succeeds
    checkRepeatBreaker rb0 "lean_goal" goalArgs1 `shouldBe` BreakerAllow
    let rb1 = recordRepeatOutcome rb0 "lean_goal" goalArgs1 True

    -- 2nd identical call (differing only in key order and cosmetic 'status'): intercepted immediately
    case checkRepeatBreaker rb1 "lean_goal" goalArgs2 of
      BreakerIntercept msg -> do
        msg `shouldSatisfy` T.isInfixOf "already succeeded"
        msg `shouldSatisfy` T.isInfixOf "lean_goal"
      BreakerAllow -> expectationFailure "Expected BreakerIntercept on 2nd identical succeeded call"

    -- Mutating tool resets breaker and is always allowed
    let writeArgs = PDict [("path", PStr "A.lean"), ("content", PStr "theorem t : True := trivial")]
    checkRepeatBreaker rb1 "write_file" writeArgs `shouldBe` BreakerAllow
    let rbAfterWrite = recordRepeatOutcome rb1 "write_file" writeArgs True
    checkRepeatBreaker rbAfterWrite "write_file" writeArgs `shouldBe` BreakerAllow
    checkRepeatBreaker rbAfterWrite "lean_goal" goalArgs1 `shouldBe` BreakerAllow

    -- Failure path: 1st call fails -> 2nd call (1st retry) allowed -> fails -> 3rd call intercepted
    let rbFail0 = emptyRepeatBreaker
    checkRepeatBreaker rbFail0 "lean_goal" goalArgs1 `shouldBe` BreakerAllow
    let rbFail1 = recordRepeatOutcome rbFail0 "lean_goal" goalArgs1 False
    checkRepeatBreaker rbFail1 "lean_goal" goalArgs2 `shouldBe` BreakerAllow
    let rbFail2 = recordRepeatOutcome rbFail1 "lean_goal" goalArgs2 False
    case checkRepeatBreaker rbFail2 "lean_goal" goalArgs1 of
      BreakerIntercept msg -> do
        msg `shouldSatisfy` T.isInfixOf "already failed twice"
        msg `shouldSatisfy` T.isInfixOf "lean_goal"
      BreakerAllow -> expectationFailure "Expected BreakerIntercept on 3rd consecutive failed call"

    -- Mutating tool also resets failure streak while preserving rbStripKeys
    let rbCustom = rbFail2 {rbStripKeys = ["status", "timestamp"]}
        rbReset = recordRepeatOutcome rbCustom "patch" writeArgs True
    rbStripKeys rbReset `shouldBe` ["status", "timestamp"]
    checkRepeatBreaker rbReset "lean_goal" goalArgs1 `shouldBe` BreakerAllow

    -- Fail once -> retry succeeds -> next identical call intercepts as "already succeeded"
    let rbRecover1 = recordRepeatOutcome emptyRepeatBreaker "lean_goal" goalArgs1 False
        rbRecover2 = recordRepeatOutcome rbRecover1 "lean_goal" goalArgs1 True
    rbConsecutiveCount rbRecover2 `shouldBe` 1
    case checkRepeatBreaker rbRecover2 "lean_goal" goalArgs2 of
      BreakerIntercept msg -> msg `shouldSatisfy` T.isInfixOf "already succeeded"
      BreakerAllow -> expectationFailure "Expected BreakerIntercept after recovered call"

  it "isToolResultSuccess detects error prefixes and non-null JSON error keys" $ do
    isToolResultSuccess "Error: file not found" `shouldBe` False
    isToolResultSuccess "  error reading file" `shouldBe` False
    isToolResultSuccess "{\"error\": \"boom\"}" `shouldBe` False
    isToolResultSuccess "{\"error\": {\"code\": 1}}" `shouldBe` False
    isToolResultSuccess "{\"error\": null, \"ok\": true}" `shouldBe` True
    isToolResultSuccess "{\"ok\": true}" `shouldBe` True
    isToolResultSuccess "theorem t : True := trivial" `shouldBe` True

  it "hasLeakedToolCall catches [call NAME {...}], raw JSON tool calls (name+arguments, tool+args, function.name+arguments, fenced json, validTools match) and ignores plain prose JSON" $ do
    let tools = ["read_file", "patch", "lean_goal"]

    -- CLM text call notation
    hasLeakedToolCall tools "[call read_file {\"path\": \"A.lean\"}]" `shouldBe` True
    hasTextCall "[call read_file {\"path\": \"A.lean\"}]" `shouldBe` True

    -- Raw JSON tool calls
    hasLeakedToolCall [] "{\"name\": \"read_file\", \"arguments\": {\"path\": \"A.lean\"}}" `shouldBe` True
    hasLeakedToolCall [] "```json\n{\"tool\": \"lean_goal\", \"args\": {}}\n```" `shouldBe` True
    hasLeakedToolCall [] "{\"function\": {\"name\": \"patch\", \"arguments\": {}}}" `shouldBe` True
    hasLeakedToolCall [] "{\"tool_name\": \"lean_goal\", \"parameters\": {\"line\": 10}}" `shouldBe` True
    hasLeakedToolCall [] "[{\"name\": \"read_file\", \"arguments\": {\"path\": \"A.lean\"}}]" `shouldBe` True

    -- Inline JSON tool call embedded in prose (including braces, escaped quotes & escaped backslashes)
    hasLeakedToolCall [] "Let me inspect it: {\"name\": \"write_file\", \"arguments\": {\"path\": \"C:\\\\\", \"content\": \"fn() { return \\\"}\\\"; }\"}} right now." `shouldBe` True

    -- Unclosed prose brace before inline JSON tool call
    hasLeakedToolCall [] "Set {x | x > 0 and {\"name\": \"read_file\", \"arguments\": {\"path\": \"A.lean\"}}" `shouldBe` True

    -- Bare tool name without args caught when in validTools, ignored when validTools is empty
    hasLeakedToolCall tools "{\"tool\": \"read_file\"}" `shouldBe` True
    hasLeakedToolCall [] "{\"tool\": \"read_file\"}" `shouldBe` False

    -- Plain prose JSON MUST be ignored even when validTools is non-empty
    hasLeakedToolCall tools "{\"name\": \"Theorem 1\", \"status\": \"open\"}" `shouldBe` False
    hasLeakedToolCall [] "{\"name\": \"Theorem 1\", \"status\": \"open\"}" `shouldBe` False
    hasLeakedToolCall tools "{\"name\": \"Alice\"}" `shouldBe` False
    hasLeakedToolCall [] "{\"name\": \"Alice\"}" `shouldBe` False
    hasLeakedToolCall tools "Normal final answer without any leaked calls." `shouldBe` False

  it "formatGuidanceRefresh escapes section quotes, wraps body in <guidance_refresh>, and returns Nothing on empty section or body" $ do
    formatGuidanceRefresh "" "some body" `shouldBe` Nothing
    formatGuidanceRefresh "   \n " "some body" `shouldBe` Nothing
    formatGuidanceRefresh "Proof" "" `shouldBe` Nothing
    formatGuidanceRefresh "Proof" "   \t  " `shouldBe` Nothing
    formatGuidanceRefresh "  Phase \"2\" Rules  " "  Use lean_goal sparingly.  "
      `shouldBe` Just "<guidance_refresh section=\"Phase &quot;2&quot; Rules\">\nUse lean_goal sparingly.\n</guidance_refresh>"
