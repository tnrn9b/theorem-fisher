-- | Deferred tool discovery and cache-friendly @call_tool@ proxy.
--
-- Partitions registered tools into eager core tools vs. deferred long-tail
-- or MCP tools, exposing two static proxy tools (@search_tools@ and
-- @call_tool@) so the top-level @tools@ array remains constant across turns.
module Fisher.Tools.Deferred
  ( DeferredConfig (..)
  , defaultDeferredConfig
  , DeferredEntry (..)
  , DeferredCatalog (..)
  , buildDeferredCatalog
  , searchToolsSchema
  , callToolSchema
  , renderCatalogSummary
  , searchDeferredTools
  , dispatchDeferredCall
  ) where

import Data.List (sort, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T

import Fisher.Py.Value (PyVal (..), asText, dumpsAscii, dumpsUnicode, get)
import Fisher.Tools.Registry (Registry, ToolCtx (..), handleFunctionCall, toolsetForTool)

data DeferredConfig = DeferredConfig
  { dcEagerTools :: !(S.Set Text)
  , dcSearchLimit :: !Int
  , dcMaxCatalogLine :: !Int
  }
  deriving (Eq, Show)

defaultDeferredConfig :: DeferredConfig
defaultDeferredConfig =
  DeferredConfig
    { dcEagerTools =
        S.fromList
          [ "read_file"
          , "write_file"
          , "patch"
          , "search_files"
          , "terminal"
          , "todo"
          , "memory"
          , "read_stored"
          , "recall"
          ]
    , dcSearchLimit = 8
    , dcMaxCatalogLine = 125
    }

data DeferredEntry = DeferredEntry
  { deName :: !Text
  , deToolset :: !Text
  , deOneLine :: !Text
  , deSchema :: !PyVal
  }
  deriving (Eq, Show)

data DeferredCatalog = DeferredCatalog
  { dcatEagerDefs :: ![PyVal]
  , dcatDeferred :: !(M.Map Text DeferredEntry)
  , dcatGroups :: ![(Text, [Text])]
  }
  deriving (Eq, Show)

-- | Partition @fullDefs@ into eager vs. deferred tools. When zero tools are
-- deferred, @dcatEagerDefs@ is @fullDefs@ verbatim (no proxy tools added).
-- Otherwise, @dcatEagerDefs@ is @eagerDefs <> [searchToolsSchema, callToolSchema]@,
-- which remains constant across the entire session.
buildDeferredCatalog :: DeferredConfig -> Registry -> [PyVal] -> IO DeferredCatalog
buildDeferredCatalog cfg reg fullDefs = do
  (revEager, revDeferred) <- foldlM partitionDef ([], []) fullDefs
  let eagerDefs = reverse revEager
      deferredEntries = reverse revDeferred
      deferredMap = M.fromList [(deName e, e) | e <- deferredEntries]
      grouped = M.fromListWith (<>) [(deToolset e, [deName e]) | e <- M.elems deferredMap]
      groups = [(grp, sort names) | (grp, names) <- M.toAscList grouped]
      eagerOut =
        if M.null deferredMap
          then fullDefs
          else eagerDefs <> [searchToolsSchema, callToolSchema]
  pure
    DeferredCatalog
      { dcatEagerDefs = eagerOut
      , dcatDeferred = deferredMap
      , dcatGroups = groups
      }
  where
    foldlM _ acc [] = pure acc
    foldlM f acc (x : xs) = f acc x >>= \acc' -> foldlM f acc' xs

    partitionDef (eagers, defs) def = case extractToolSchema def of
      Nothing -> pure (def : eagers, defs)
      Just (name, fnSchema)
        | name `S.member` dcEagerTools cfg -> pure (def : eagers, defs)
        | otherwise -> do
            mToolset <- toolsetForTool reg name
            let ts = case mToolset of
                  Just t | not (T.null (T.strip t)) -> t
                  _ -> fallbackToolset name
                desc = fromMaybe "" (get "description" fnSchema >>= asText)
                oneLine = compactOneLine (dcMaxCatalogLine cfg) name desc
                entry =
                  DeferredEntry
                    { deName = name
                    , deToolset = ts
                    , deOneLine = oneLine
                    , deSchema = fnSchema
                    }
            pure (eagers, entry : defs)

extractToolSchema :: PyVal -> Maybe (Text, PyVal)
extractToolSchema def = case get "function" def of
  Just fn -> (\n -> (n, fn)) <$> (get "name" fn >>= asText)
  Nothing -> (\n -> (n, def)) <$> (get "name" def >>= asText)

fallbackToolset :: Text -> Text
fallbackToolset name = case T.stripPrefix "mcp_" name of
  Just rest ->
    let srv = T.takeWhile (/= '_') rest
     in if T.null srv then "other" else "mcp_" <> srv
  Nothing -> "other"

compactOneLine :: Int -> Text -> Text -> Text
compactOneLine maxLen name desc
  | maxLen <= 0 = ""
  | T.length base <= maxLen = base
  | maxLen <= 3 = T.take maxLen base
  | otherwise = T.take (maxLen - 3) base <> "..."
  where
    normDesc = T.unwords (T.words desc)
    base = if T.null normDesc then name else name <> ": " <> normDesc

searchToolsSchema :: PyVal
searchToolsSchema =
  PDict
    [ ("type", PStr "function")
    , ( "function"
      , PDict
          [ ("name", PStr "search_tools")
          , ( "description"
            , PStr
                "Discover deferred tools and fetch their parameter schemas without altering the tool list. \
                \Pass select=[name,...] for batch schema lookup, query=\"...\" for name-first search, or omit both for a grouped 1-line catalog."
            )
          , ( "parameters"
            , PDict
                [ ("type", PStr "object")
                , ( "properties"
                  , PDict
                      [ ( "select"
                        , PDict
                            [ ("type", PStr "array")
                            , ("items", PDict [("type", PStr "string")])
                            , ("description", PStr "Exact deferred tool names to return full schemas for in one batch.")
                            ]
                        )
                      , ( "query"
                        , PDict
                            [ ("type", PStr "string")
                            , ("description", PStr "Search query matched primarily against tool names and toolsets, then descriptions.")
                            ]
                        )
                      , ( "limit"
                        , PDict
                            [ ("type", PStr "integer")
                            , ("minimum", PInt 1)
                            , ("description", PStr "Maximum number of search matches to return (clamped to [1..8], default 8).")
                            ]
                        )
                      ]
                  )
                , ("required", PList [])
                ]
            )
          ]
      )
    ]

callToolSchema :: PyVal
callToolSchema =
  PDict
    [ ("type", PStr "function")
    , ( "function"
      , PDict
          [ ("name", PStr "call_tool")
          , ( "description"
            , PStr "Invoke a deferred tool by exact name with an arguments object. Use search_tools first to inspect its parameters schema."
            )
          , ( "parameters"
            , PDict
                [ ("type", PStr "object")
                , ( "properties"
                  , PDict
                      [ ( "name"
                        , PDict
                            [ ("type", PStr "string")
                            , ("description", PStr "Exact name of the deferred tool to call.")
                            ]
                        )
                      , ( "arguments"
                        , PDict
                            [ ("type", PStr "object")
                            , ("description", PStr "JSON arguments object matching the target tool's parameters schema.")
                            ]
                        )
                      ]
                  )
                , ("required", PList [PStr "name"])
                ]
            )
          ]
      )
    ]

renderCatalogSummary :: DeferredCatalog -> Text
renderCatalogSummary cat
  | M.null (dcatDeferred cat) = ""
  | otherwise =
      T.intercalate
        "\n"
        [ "[" <> grp <> "]\n" <> T.intercalate "\n" ["  - " <> deOneLine entry | n <- names, Just entry <- [M.lookup n (dcatDeferred cat)]]
        | (grp, names) <- dcatGroups cat
        ]

searchDeferredTools :: DeferredConfig -> DeferredCatalog -> PyVal -> Text
searchDeferredTools cfg cat args = case selectNames of
  Just names ->
    let step n (sel, unk) = case M.lookup n (dcatDeferred cat) of
          Just entry -> (deSchema entry : sel, unk)
          Nothing -> (sel, PStr n : unk)
        (selected, unknown) = foldr step ([], []) names
     in dumpsUnicode (PDict [("selected", PList selected), ("unknown", PList unknown)])
  Nothing -> case queryText of
    Just q ->
      let maxLim = max 1 (dcSearchLimit cfg)
          lim = case get "limit" args of
            Just (PInt n) -> fromIntegral (max 1 (min (toInteger maxLim) n))
            _ -> maxLim
          qLow = T.toLower q
          tokens = tokenizeQuery qLow
          scored =
            [ (sc, entry)
            | entry <- M.elems (dcatDeferred cat)
            , let sc = scoreEntry qLow tokens entry
            , sc > 0
            ]
          ranked = sortOn (\(sc, entry) -> (Down sc, deName entry)) scored
          totalMatches = length ranked
          taken = take lim ranked
       in dumpsUnicode $
            PDict
              [ ("matches", PList (map (deSchema . snd) taken))
              , ("total_matches", PInt (fromIntegral totalMatches))
              , ("truncated", PBool (totalMatches > length taken))
              ]
    Nothing ->
      dumpsUnicode $
        PDict
          [ ( "groups"
            , PList
                [ PDict
                    [ ("group", PStr grp)
                    , ("tools", PList [PStr (deOneLine entry) | n <- names, Just entry <- [M.lookup n (dcatDeferred cat)]])
                    ]
                | (grp, names) <- dcatGroups cat
                ]
            )
          , ("total_deferred", PInt (fromIntegral (M.size (dcatDeferred cat))))
          ]
  where
    selectNames = case get "select" args of
      Just (PList xs) ->
        let ns = [s | PStr s <- xs]
         in if null ns then Nothing else Just ns
      _ -> Nothing
    queryText = case get "query" args >>= asText of
      Just raw ->
        let s = T.strip raw
         in if T.null s then Nothing else Just s
      Nothing -> Nothing

tokenizeQuery :: Text -> [Text]
tokenizeQuery q =
  let rawTokens = filter (not . T.null) (T.words (T.map sepToSpace q))
   in if null rawTokens then [q] else rawTokens
  where
    sepToSpace c
      | c `elem` ['_', '-', '/', ':'] = ' '
      | otherwise = c

scoreEntry :: Text -> [Text] -> DeferredEntry -> Int
scoreEntry qLow tokens entry
  | nLow == qLow = 100
  | qLow `T.isPrefixOf` nLow = 80
  | qLow `T.isInfixOf` nLow = 60
  | all (`T.isInfixOf` ntLow) tokens = 45
  | overlap > 0 = 20 + overlap
  | otherwise = 0
  where
    nLow = T.toLower (deName entry)
    tsLow = T.toLower (deToolset entry)
    ntLow = nLow <> " " <> tsLow
    olLow = T.toLower (deOneLine entry)
    overlap = length [t | t <- tokens, t `T.isInfixOf` olLow]

dispatchDeferredCall :: Registry -> DeferredCatalog -> ToolCtx -> PyVal -> IO Text
dispatchDeferredCall reg cat ctx args = case get "name" args >>= asText of
  Nothing -> pure (errJson "call_tool requires a non-empty string 'name'")
  Just rawName ->
    let targetName = T.strip rawName
     in if T.null targetName
          then pure (errJson "call_tool requires a non-empty string 'name'")
          else
            if targetName `elem` ["call_tool", "search_tools"]
              then pure (errJson ("Recursive deferred call to '" <> targetName <> "' is not allowed"))
              else case parseArgs (get "arguments" args) of
                Left msg -> pure (errJson msg)
                Right targetArgs
                  | not (M.member targetName (dcatDeferred cat)) ->
                      pure (errJson ("Tool '" <> targetName <> "' is not a deferred tool in this catalog"))
                  | not (maybe True (targetName `elem`) (tcEnabledTools ctx)) ->
                      pure (errJson ("Tool '" <> targetName <> "' is not enabled in this session"))
                  | otherwise -> handleFunctionCall reg ctx targetName targetArgs
  where
    parseArgs Nothing = Right (PDict [])
    parseArgs (Just PNull) = Right (PDict [])
    parseArgs (Just d@(PDict _)) = Right d
    parseArgs (Just _) = Left "call_tool 'arguments' must be a JSON object"

    errJson msg = dumpsAscii (PDict [("error", PStr msg)])
