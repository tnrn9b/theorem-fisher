module Fisher.Tools.DeferredSpec (spec) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Test.Hspec

import Fisher.Py.Value
import Fisher.Tools.Deferred
import Fisher.Tools.Registry

mkTestTool :: Text -> Text -> Text -> (ToolCtx -> PyVal -> IO Text) -> ToolDef
mkTestTool name toolset desc handler =
  ToolDef
    { tdName = name
    , tdToolset = toolset
    , tdSchema =
        PDict
          [ ("name", PStr name)
          , ("description", PStr desc)
          , ( "parameters"
            , PDict
                [ ("type", PStr "object")
                , ("properties", PDict [("x", PDict [("type", PStr "string")])])
                ]
            )
          ]
    , tdHandler = handler
    , tdCheck = Nothing
    , tdRequiresEnv = []
    , tdEmoji = ""
    }

defNames :: [PyVal] -> [Text]
defNames defs = [n | d <- defs, Just fn <- [get "function" d], Just (PStr n) <- [get "name" fn]]

parseJson :: Text -> IO PyVal
parseJson t = case loads (TE.encodeUtf8 t) of
  Left err -> expectationFailure ("Invalid JSON: " <> err <> " in " <> T.unpack t) >> pure PNull
  Right v -> pure v

spec :: Spec
spec = describe "Fisher.Tools.Deferred" $ do
  it "buildDeferredCatalog partitions eager vs deferred tools, omits proxies when nothing is deferred, caps 1-line catalog entries at 125 chars, and keeps dcatEagerDefs constant across search_tools calls" $ do
    reg <- newRegistry
    register reg (mkTestTool "read_file" "file" "Read a file." (\_ _ -> pure "{}"))
    register reg (mkTestTool "write_file" "file" "Write a file." (\_ _ -> pure "{}"))
    (fileDefs, _) <- getToolDefinitions reg (Just ["file"]) Nothing
    let onlyEagerDefs = filter (\d -> case get "function" d >>= get "name" of Just (PStr n) -> n `elem` ["read_file", "write_file"]; _ -> False) fileDefs
    catEmpty <- buildDeferredCatalog defaultDeferredConfig reg onlyEagerDefs
    dcatEagerDefs catEmpty `shouldBe` onlyEagerDefs
    M.null (dcatDeferred catEmpty) `shouldBe` True
    dcatGroups catEmpty `shouldBe` []
    renderCatalogSummary catEmpty `shouldBe` ""

    let longDesc = "Line one\n\twith   extra   spaces " <> T.replicate 140 "x"
    register reg (mkTestTool "mcp_lean_goal" "mcp-lean" "Inspect Lean goal state." (\_ _ -> pure "{}"))
    register reg (mkTestTool "mcp_lean_search" "mcp-lean" longDesc (\_ _ -> pure "{}"))
    register reg (mkTestTool "web_fetch" "web_fetch" "Fetch a web page." (\_ _ -> pure "{}"))
    let syntheticMcp =
          PDict
            [ ("type", PStr "function")
            , ( "function"
              , PDict
                  [ ("name", PStr "mcp_z3_check")
                  , ("description", PStr "Check via z3.")
                  , ("parameters", PDict [("type", PStr "object"), ("properties", PDict [])])
                  ]
              )
            ]
        syntheticOther =
          PDict
            [ ("type", PStr "function")
            , ( "function"
              , PDict
                  [ ("name", PStr "custom_unregistered")
                  , ("description", PStr "Custom helper.")
                  , ("parameters", PDict [("type", PStr "object"), ("properties", PDict [])])
                  ]
              )
            ]
    regDefs <- mapM (\n -> do Just td <- lookupTool reg n; pure (PDict [("type", PStr "function"), ("function", tdSchema td)])) ["read_file", "mcp_lean_goal", "mcp_lean_search", "web_fetch"]
    let fullDefs = regDefs <> [syntheticMcp, syntheticOther]

    cat <- buildDeferredCatalog defaultDeferredConfig reg fullDefs
    defNames (dcatEagerDefs cat) `shouldBe` ["read_file", "search_tools", "call_tool"]
    M.keys (dcatDeferred cat) `shouldMatchList` ["mcp_lean_goal", "mcp_lean_search", "web_fetch", "mcp_z3_check", "custom_unregistered"]
    dcatGroups cat
      `shouldBe` [ ("mcp-lean", ["mcp_lean_goal", "mcp_lean_search"])
                 , ("mcp_z3", ["mcp_z3_check"])
                 , ("other", ["custom_unregistered"])
                 , ("web_fetch", ["web_fetch"])
                 ]
    case M.lookup "mcp_lean_search" (dcatDeferred cat) of
      Nothing -> expectationFailure "missing mcp_lean_search"
      Just e -> do
        T.length (deOneLine e) `shouldSatisfy` (<= 125)
        T.any (`elem` ['\n', '\r', '\t']) (deOneLine e) `shouldBe` False
        "mcp_lean_search: Line one with extra spaces" `T.isPrefixOf` deOneLine e `shouldBe` True
        "..." `T.isSuffixOf` deOneLine e `shouldBe` True

    let beforeDefs = dcatEagerDefs cat
    _ <- pure (searchDeferredTools defaultDeferredConfig cat (PDict [("select", PList [PStr "mcp_lean_goal"])]))
    _ <- pure (searchDeferredTools defaultDeferredConfig cat (PDict [("query", PStr "lean")]))
    _ <- pure (searchDeferredTools defaultDeferredConfig cat (PDict []))
    dcatEagerDefs cat `shouldBe` beforeDefs
    T.isInfixOf "[mcp-lean]" (renderCatalogSummary cat) `shouldBe` True

  it "searchDeferredTools supports grouped catalog overview, batch select=[...] with unknown reporting, and name-first ranked query with limit=8 clamping" $ do
    reg <- newRegistry
    let mk n ts desc = register reg (mkTestTool n ts desc (\_ _ -> pure "{}"))
    -- Ranking test entries for query "foo"
    mk "foo" "grp_b" "unrelated description"
    mk "foo_prefix" "grp_a" "unrelated description"
    mk "bar_foo_mid" "grp_a" "unrelated description"
    mk "alpha_beta" "foo_toolset" "unrelated description"
    mk "desc_two" "grp_c" "helper foo bar tool"
    mk "desc_one" "grp_c" "contains foo only"
    -- Extra entries to test limit=8 clamping (10 total matching "item")
    mapM_ (\i -> mk ("item_" <> T.justifyRight 2 '0' (T.pack (show i))) "items" ("Item number " <> T.pack (show i))) [1 .. 10 :: Int]

    names <- allToolNames reg
    fullDefs <- getDefinitions reg (S.fromList names)
    cat <- buildDeferredCatalog defaultDeferredConfig reg fullDefs

    -- Mode C: catalog overview
    overviewVal <- parseJson (searchDeferredTools defaultDeferredConfig cat (PDict []))
    get "total_deferred" overviewVal `shouldBe` Just (PInt 16)
    case get "groups" overviewVal of
      Just (PList gs) -> do
        length gs `shouldBe` 5
        [g | gObj <- gs, Just (PStr g) <- [get "group" gObj]]
          `shouldBe` ["foo_toolset", "grp_a", "grp_b", "grp_c", "items"]
      _ -> expectationFailure "expected groups list"

    -- Mode A: batch select
    selVal <- parseJson (searchDeferredTools defaultDeferredConfig cat (PDict [("select", PList [PStr "foo", PStr "missing_tool", PStr "desc_one"])]))
    case get "selected" selVal of
      Just (PList ss) -> [n | s <- ss, Just (PStr n) <- [get "name" s]] `shouldBe` ["foo", "desc_one"]
      _ -> expectationFailure "expected selected list"
    get "unknown" selVal `shouldBe` Just (PList [PStr "missing_tool"])

    -- Mode B: name-first ranking ("foo bar") and single-token ("foo")
    qFoo <- parseJson (searchDeferredTools defaultDeferredConfig cat (PDict [("query", PStr "foo")]))
    case get "matches" qFoo of
      Just (PList ms) ->
        [n | m <- ms, Just (PStr n) <- [get "name" m]]
          `shouldBe` ["foo", "foo_prefix", "bar_foo_mid", "alpha_beta", "desc_one", "desc_two"]
      _ -> expectationFailure "expected matches list"
    get "total_matches" qFoo `shouldBe` Just (PInt 6)
    get "truncated" qFoo `shouldBe` Just (PBool False)

    -- Two-token overlap tie-breaking on description ("foo bar")
    qTwo <- parseJson (searchDeferredTools defaultDeferredConfig cat (PDict [("query", PStr "foo bar")]))
    case get "matches" qTwo of
      Just (PList ms) -> do
        let gotNames = [n | m <- ms, Just (PStr n) <- [get "name" m]]
        take 2 gotNames `shouldBe` ["bar_foo_mid", "desc_two"]
        gotNames `shouldBe` ["bar_foo_mid", "desc_two", "desc_one", "foo", "foo_prefix"]
      _ -> expectationFailure "expected matches list"

    -- Limit clamping: > 8 clamps to 8, < 1 clamps to 1
    qClampedHi <- parseJson (searchDeferredTools defaultDeferredConfig cat (PDict [("query", PStr "item"), ("limit", PInt 99)]))
    case get "matches" qClampedHi of
      Just (PList ms) -> length ms `shouldBe` 8
      _ -> expectationFailure "expected 8 matches"
    get "total_matches" qClampedHi `shouldBe` Just (PInt 10)
    get "truncated" qClampedHi `shouldBe` Just (PBool True)

    qClampedLo <- parseJson (searchDeferredTools defaultDeferredConfig cat (PDict [("query", PStr "item"), ("limit", PInt 0)]))
    case get "matches" qClampedLo of
      Just (PList ms) -> length ms `shouldBe` 1
      _ -> expectationFailure "expected 1 match"
    get "truncated" qClampedLo `shouldBe` Just (PBool True)

    -- Huge Integer limits (2^63, 2^64) clamp in Integer before Int conversion without overflowing
    qHuge63 <- parseJson (searchDeferredTools defaultDeferredConfig cat (PDict [("query", PStr "item"), ("limit", PInt (2 ^ (63 :: Int)))]))
    case get "matches" qHuge63 of
      Just (PList ms) -> length ms `shouldBe` 8
      _ -> expectationFailure "expected 8 matches for limit=2^63"
    get "truncated" qHuge63 `shouldBe` Just (PBool True)

    qHuge64 <- parseJson (searchDeferredTools defaultDeferredConfig cat (PDict [("query", PStr "item"), ("limit", PInt (2 ^ (64 :: Int)))]))
    case get "matches" qHuge64 of
      Just (PList ms) -> length ms `shouldBe` 8
      _ -> expectationFailure "expected 8 matches for limit=2^64"
    get "truncated" qHuge64 `shouldBe` Just (PBool True)

  it "dispatchDeferredCall dispatches allowed deferred tools via handleFunctionCall, rejects recursive call_tool/search_tools, rejects non-object arguments, and strictly enforces tcEnabledTools allow-lists" $ do
    callsRef <- newIORef ([] :: [(Text, PyVal)])
    reg <- newRegistry
    register reg (mkTestTool "read_file" "file" "Read a file." (\_ a -> modifyIORef' callsRef (<> [("read_file", a)]) >> pure "{\"ok\": \"read\"}"))
    register reg (mkTestTool "mcp_lean_goal" "mcp-lean" "Get goal." (\_ a -> modifyIORef' callsRef (<> [("mcp_lean_goal", a)]) >> pure (dumpsAscii (PDict [("goal", PStr "1 = 1"), ("args", a)]))))
    register reg (mkTestTool "mcp_lean_search" "mcp-lean" "Search Lean." (\_ a -> modifyIORef' callsRef (<> [("mcp_lean_search", a)]) >> pure "{\"hits\": []}"))

    names <- allToolNames reg
    fullDefs <- getDefinitions reg (S.fromList names)
    cat <- buildDeferredCatalog defaultDeferredConfig reg fullDefs

    -- Authorized dispatch with explicit arguments
    res1 <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "mcp_lean_goal"), ("arguments", PDict [("x", PStr "hi")])])
    get "goal" res1 `shouldBe` Just (PStr "1 = 1")
    get "args" res1 `shouldBe` Just (PDict [("x", PStr "hi")])

    -- Omitted and null arguments default to {}
    res2 <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "mcp_lean_goal")])
    get "args" res2 `shouldBe` Just (PDict [])
    res3 <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "mcp_lean_goal"), ("arguments", PNull)])
    get "args" res3 `shouldBe` Just (PDict [])

    -- Rejects missing/empty name
    errNoName <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("arguments", PDict [])])
    case get "error" errNoName of Just (PStr _) -> pure (); _ -> expectationFailure "expected error for missing name"
    errEmptyName <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "  ")])
    case get "error" errEmptyName of Just (PStr _) -> pure (); _ -> expectationFailure "expected error for empty name"

    -- Rejects recursive call_tool / search_tools
    errRec1 <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "call_tool"), ("arguments", PDict [])])
    case get "error" errRec1 of Just (PStr _) -> pure (); _ -> expectationFailure "expected error for recursive call_tool"
    errRec2 <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "search_tools"), ("arguments", PDict [])])
    case get "error" errRec2 of Just (PStr _) -> pure (); _ -> expectationFailure "expected error for recursive search_tools"

    -- Rejects non-object arguments
    errBadArgs <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "mcp_lean_goal"), ("arguments", PList [PStr "bad"])])
    case get "error" errBadArgs of Just (PStr _) -> pure (); _ -> expectationFailure "expected error for list arguments"
    errStrArgs <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "mcp_lean_goal"), ("arguments", PStr "bad")])
    case get "error" errStrArgs of Just (PStr _) -> pure (); _ -> expectationFailure "expected error for string arguments"

    -- Rejects eager tools or unknown tools not in dcatDeferred
    errEager <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "read_file"), ("arguments", PDict [])])
    case get "error" errEager of Just (PStr _) -> pure (); _ -> expectationFailure "expected error for eager tool via call_tool"
    errUnknown <- parseJson =<< dispatchDeferredCall reg cat defaultCtx (PDict [("name", PStr "nope_tool"), ("arguments", PDict [])])
    case get "error" errUnknown of Just (PStr _) -> pure (); _ -> expectationFailure "expected error for unknown tool"

    -- Strictly enforces tcEnabledTools allow-list
    let restrictedCtx = defaultCtx { tcEnabledTools = Just ["mcp_lean_goal"] }
    resAllowed <- parseJson =<< dispatchDeferredCall reg cat restrictedCtx (PDict [("name", PStr "mcp_lean_goal"), ("arguments", PDict [])])
    get "goal" resAllowed `shouldBe` Just (PStr "1 = 1")
    errBlocked <- parseJson =<< dispatchDeferredCall reg cat restrictedCtx (PDict [("name", PStr "mcp_lean_search"), ("arguments", PDict [])])
    case get "error" errBlocked of Just (PStr _) -> pure (); _ -> expectationFailure "expected error when blocked by tcEnabledTools"

    -- Verify blocked/rejected calls never reached handlers
    recorded <- readIORef callsRef
    map fst recorded `shouldBe` ["mcp_lean_goal", "mcp_lean_goal", "mcp_lean_goal", "mcp_lean_goal"]
