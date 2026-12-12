{-# LANGUAGE BangPatterns #-}

-- | Two-stage grammar-constrained tool-calling adapter for OpenAI-compatible
-- @ChatCompletions@ endpoints:
--
-- * Stage 1 (action routing): compact 1-line tool catalog + distilled routing
--   rubric + boundary-safe sliding window with @response_format: json_schema@
--   (@strict: true@, @name: "next_action"@, @temperature: 0@).
-- * Stage 2a (assistant reply): full conversation with leaked tool-JSON
--   detection and corrective retry.
-- * Stage 2b (single-tool arguments): full conversation + single chosen tool's
--   JSON Schema (@strict: false@, @temperature: 0@) -> defensive fence
--   stripping -> 'Fisher.JsonSchema.validateSchema' with repair retry ->
--   canonical repeat-call interception -> normalized @tool_calls@ output.
module Fisher.LLM.TwoStage
  ( CallResult (..)
  , ToolEntry (..)
  , extractToolEntries
  , renderStage1Catalog
  , stage1Schema
  , normalizeToolParamSchema
  , trimSlidingWindow
  , distillRoutingRubric
  , detectRepeatFromMessages
  , hasLeakedToolJson
  , combineUsage
  , isStage1RequestBody
  , callModelTwoStage
  ) where

import Control.Applicative ((<|>))
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.List (foldl', sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V

import Fisher.JsonSchema (validateSchema)
import qualified Fisher.LLM.Chat as Chat
import Fisher.LLM.Errors (LLMError (..))
import Fisher.LLM.Http (HttpResp (..), Runtime, Transport, chatTimeouts, sdkSend)
import Fisher.LLM.Normalize
  ( Assistant (..)
  , Outcome (..)
  , Usage (..)
  , buildAssistantMessage
  , coerceContent
  , outcomeOf
  , responseInvalid
  )
import Fisher.LLM.Types
  ( ApiMode (..)
  , Env (..)
  , HttpReq (..)
  , Settings (..)
  , ToolCallingMode (..)
  , TwoStageConfig (..)
  )
import Fisher.Py.Value (PyVal (..), delete, dumpsUnicode, get, loads, obj, set, str)

-- | Result of a single model call (shared with "Fisher.LLM.Client").
data CallResult
  = CallInvalid PyVal
  -- ^ the response arrived but has no choices / content / output
  -- (upstream's invalid-shape retry); the decoded response
  | CallOk Outcome PyVal
  -- ^ the normalized outcome and the decoded response

-- | Normalized metadata for a single tool exposed to Stage 1 / Stage 2b.
data ToolEntry = ToolEntry
  { teName :: !Text
  , teDescription :: !Text
  , teOneLine :: !Text
  , teParameters :: !PyVal
  }
  deriving (Eq, Show)

-- | Extract deduplicated 'ToolEntry' values from OpenAI @tools@ definitions,
-- capping each 'teOneLine' to @max 24 maxLine@ characters with collapsed
-- whitespace and newlines.
extractToolEntries :: Int -> [PyVal] -> [ToolEntry]
extractToolEntries maxLine = reverse . snd . foldl' step (Set.empty, [])
  where
    limit = max 24 maxLine
    step (seen, acc) rawTool =
      let fn = case get "function" rawTool of
            Just d@(PDict _) -> d
            _ -> rawTool
          mName = case get "name" fn of
            Just (PStr n) ->
              let t = T.strip n
               in if T.null t then Nothing else Just t
            _ -> Nothing
       in case mName of
            Nothing -> (seen, acc)
            Just name
              | Set.member name seen -> (seen, acc)
              | otherwise ->
                  let desc = case get "description" fn of
                        Just (PStr d) -> T.strip d
                        _ -> ""
                      summary = T.unwords (T.words desc)
                      rawLine =
                        if T.null summary
                          then "- " <> name
                          else "- " <> name <> ": " <> summary
                      oneLine =
                        if T.length rawLine <= limit
                          then rawLine
                          else T.stripEnd (T.take (limit - 3) rawLine) <> "..."
                      params =
                        fromMaybe
                          (obj [("type", str "object"), ("properties", obj [])])
                          (get "parameters" fn)
                      entry =
                        ToolEntry
                          { teName = name
                          , teDescription = desc
                          , teOneLine = oneLine
                          , teParameters = params
                          }
                   in (Set.insert name seen, entry : acc)

-- | Render the Stage 1 compact 1-line tool catalog.
renderStage1Catalog :: [ToolEntry] -> Text
renderStage1Catalog = T.intercalate "\n" . map teOneLine

-- | JSON Schema for Stage 1 action routing (@{"next": "reply" | "<tool>"}@).
stage1Schema :: [Text] -> PyVal
stage1Schema toolNames =
  let allowed = "reply" : filter (/= "reply") toolNames
   in obj
        [ ("type", str "object")
        , ( "properties"
          , obj
              [ ( "next"
                , obj
                    [ ("type", str "string")
                    , ("enum", PList (map str allowed))
                    ]
                )
              ]
          )
        , ("required", PList [str "next"])
        , ("additionalProperties", PBool False)
        ]

-- | Build an OpenAI @response_format@ dict for @json_schema@.
jsonSchemaResponseFormat :: Bool -> Text -> PyVal -> PyVal
jsonSchemaResponseFormat strict schemaName schema =
  obj
    [ ("type", str "json_schema")
    , ( "json_schema"
      , obj
          [ ("name", str schemaName)
          , ("strict", PBool strict)
          , ("schema", schema)
          ]
      )
    ]

-- | Sanitize a tool name into an ASCII @[A-Za-z0-9_-]@ schema identifier.
sanitizeSchemaName :: Text -> Text
sanitizeSchemaName raw =
  let cleaned = T.map (\c -> if isSafe c then c else '_') raw
   in if T.null cleaned then "tool" else cleaned
  where
    isSafe c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '_' || c == '-'

stage2bSchemaName :: Text -> Text
stage2bSchemaName toolName = T.take 64 ("tool_args_" <> sanitizeSchemaName toolName)

-- | Detect whether a serialized ChatCompletions request body is a Stage 1
-- action-routing sub-call (@response_format.json_schema.name == "next_action"@).
isStage1RequestBody :: Maybe PyVal -> Bool
isStage1RequestBody mBody =
  case mBody >>= get "response_format" >>= get "json_schema" >>= get "name" of
    Just (PStr "next_action") -> True
    _ -> False

-- | Ensure a tool parameter schema is a @PDict@ with @"type": "object"@ and a
-- @"properties"@ dict while preserving existing schema constraints.
normalizeToolParamSchema :: PyVal -> PyVal
normalizeToolParamSchema = \case
  d@(PDict _) ->
    let d1 = case get "type" d of
          Just (PStr "object") -> d
          _ -> set "type" (str "object") d
        d2 = case get "properties" d1 of
          Just (PDict _) -> d1
          _ -> set "properties" (obj []) d1
     in d2
  _ -> obj [("type", str "object"), ("properties", obj [])]

-- | Extract plain text content from a chat message dict.
extractMessageText :: PyVal -> Text
extractMessageText m = case get "content" m of
  Nothing -> ""
  Just c -> case coerceContent c of
    PStr s -> s
    _ -> ""

isRole :: Text -> PyVal -> Bool
isRole r m = get "role" m == Just (PStr r)

isSystemMsg :: PyVal -> Bool
isSystemMsg = isRole "system"

isToolMsg :: PyVal -> Bool
isToolMsg = isRole "tool"

isAssistantWithToolCalls :: PyVal -> Bool
isAssistantWithToolCalls m =
  isRole "assistant" m && case get "tool_calls" m of
    Just (PList (_ : _)) -> True
    _ -> False

assistantToolCallIds :: PyVal -> [Text]
assistantToolCallIds m = case get "tool_calls" m of
  Just (PList tcs) ->
    [ cid
    | tc <- tcs
    , Just cid <- [extractStr "id" tc <|> extractStr "call_id" tc]
    ]
  _ -> []
  where
    extractStr k d = case get k d of
      Just (PStr s) | not (T.null (T.strip s)) -> Just (T.strip s)
      _ -> Nothing

toolMsgCallId :: PyVal -> Maybe Text
toolMsgCallId m = case get "tool_call_id" m of
  Just (PStr s) | not (T.null (T.strip s)) -> Just (T.strip s)
  _ -> Nothing

-- | Trim non-system messages to a boundary-safe sliding window of at most
-- @maxMsgs@ messages (expanding backward to include the matching @assistant@
-- @tool_calls@ turn when the window starts on a @role: "tool"@ message, or
-- dropping leading orphaned @role: "tool"@ messages if no matching assistant
-- precedes them), and cap oversized tool outputs to 500 chars for Stage 1.
trimSlidingWindow :: Int -> [PyVal] -> [PyVal]
trimSlidingWindow maxMsgs rawMsgs
  | maxMsgs <= 0 = []
  | null nonSys = []
  | otherwise =
      let vec = V.fromList nonSys
          len = V.length vec
          start0 = max 0 (len - maxMsgs)
          maxExpand = max 8 maxMsgs
          slice =
            if isToolMsg (vec V.! start0)
              then case findMatchingAssistant vec start0 maxExpand of
                Just asstIdx -> V.toList (V.drop asstIdx vec)
                Nothing -> dropWhile isToolMsg (V.toList (V.drop start0 vec))
              else V.toList (V.drop start0 vec)
       in map capToolOutput slice
  where
    nonSys = filter (not . isSystemMsg) rawMsgs

    findMatchingAssistant :: V.Vector PyVal -> Int -> Int -> Maybe Int
    findMatchingAssistant vec start0 maxExpand =
      let minIdx = max 0 (start0 - maxExpand)
          -- Walk backward across contiguous tool messages immediately preceding start0
          walkBack !i !tids
            | i < minIdx = Nothing
            | isToolMsg (vec V.! i) =
                let tids' = maybe tids (: tids) (toolMsgCallId (vec V.! i))
                 in walkBack (i - 1) tids'
            | isAssistantWithToolCalls (vec V.! i) =
                let asstIds = assistantToolCallIds (vec V.! i)
                 in if null tids || null asstIds || any (`elem` asstIds) tids
                      then Just i
                      else Nothing
            | otherwise = Nothing
          initTids = maybe [] (: []) (toolMsgCallId (vec V.! start0))
       in walkBack (start0 - 1) initTids

    capToolOutput :: PyVal -> PyVal
    capToolOutput m
      | not (isToolMsg m) = m
      | otherwise =
          let txt = extractMessageText m
           in if T.length txt > 500
                then set "content" (str (T.take 497 txt <> "...")) m
                else m

-- | Concatenate @role: "system"@ messages, normalize blank-line runs, and cap
-- to @maxChars@ for Stage 1's routing rubric.
distillRoutingRubric :: Int -> [PyVal] -> Text
distillRoutingRubric maxChars msgs
  | maxChars <= 0 = ""
  | otherwise =
      let sysParts = [T.strip t | m <- msgs, isSystemMsg m, let t = extractMessageText m, not (T.null (T.strip t))]
          joined = T.intercalate "\n\n" sysParts
          normalized = collapseBlankRuns joined
       in if T.length normalized <= maxChars
            then normalized
            else
              if maxChars > 3
                then T.stripEnd (T.take (maxChars - 3) normalized) <> "..."
                else T.take maxChars normalized
  where
    collapseBlankRuns :: Text -> Text
    collapseBlankRuns =
      T.strip . T.intercalate "\n" . reverse . fst . foldl' step ([], False) . T.lines
    step (acc, prevBlank) ln =
      let isBlank = T.null (T.strip ln)
       in if isBlank
            then if prevBlank then (acc, True) else ("" : acc, True)
            else (ln : acc, False)

-- | Sum 'Usage' cleanly across Stage 1, retries, and Stage 2.
combineUsage :: Maybe Usage -> Maybe Usage -> Maybe Usage
combineUsage Nothing b = b
combineUsage a Nothing = a
combineUsage (Just a) (Just b) =
  Just
    Usage
      { uPrompt = uPrompt a + uPrompt b
      , uCompletion = uCompletion a + uCompletion b
      , uTotal = uTotal a + uTotal b
      , uCacheRead = addMaybe (uCacheRead a) (uCacheRead b)
      , uCacheWrite = addMaybe (uCacheWrite a) (uCacheWrite b)
      , uCost = addMaybe (uCost a) (uCost b)
      }
  where
    addMaybe Nothing y = y
    addMaybe x Nothing = x
    addMaybe (Just x) (Just y) = Just (x + y)

-- | Canonicalize arguments by recursively stripping cosmetic @"status"@ keys,
-- sorting dict keys lexicographically, and serializing via 'dumpsUnicode'.
canonicalizeArgs :: PyVal -> Text
canonicalizeArgs = dumpsUnicode . canon
  where
    canon = \case
      PDict kvs ->
        let kept = [(k, canon v) | (k, v) <- kvs, k /= "status"]
         in PDict (sortOn fst kept)
      PList xs -> PList (map canon xs)
      v -> v

mutatingToolPrefixes :: [Text]
mutatingToolPrefixes =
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
  ]

-- | Mutating tool classification matching @Fisher.Agent.Hygiene.isMutatingTool@.
isMutatingTool :: Text -> Bool
isMutatingTool name = any matches mutatingToolPrefixes
  where
    matches base = case T.stripPrefix base name of
      Nothing -> False
      Just rest -> case T.uncons rest of
        Nothing -> True
        Just (c, _) -> c `elem` ['_', '-', '.', ':', '/']

loadsT :: Text -> Maybe PyVal
loadsT = either (const Nothing) Just . loads . TE.encodeUtf8

-- | Tool result success heuristic matching @Fisher.Agent.Hygiene.isToolResultSuccess@.
isToolResultSuccess :: Text -> Bool
isToolResultSuccess txt
  | "error" `T.isPrefixOf` T.toLower (T.strip txt) = False
  | Just val@(PDict _) <- loadsT txt = case get "error" val of
      Just PNull -> True
      Just _ -> False
      Nothing -> True
  | otherwise = True

data RepeatState = RepeatState
  { rsLastKey :: !(Maybe (Text, Text))
  , rsLastSucceeded :: !Bool
  , rsConsecutive :: !Int
  }

emptyRepeatState :: RepeatState
emptyRepeatState = RepeatState Nothing False 0

recordCall :: RepeatState -> Text -> PyVal -> Bool -> RepeatState
recordCall rs name args succeeded
  | isMutatingTool name = emptyRepeatState
  | rsLastKey rs == Just key && rsLastSucceeded rs == succeeded =
      rs {rsConsecutive = rsConsecutive rs + 1}
  | otherwise =
      RepeatState
        { rsLastKey = Just key
        , rsLastSucceeded = succeeded
        , rsConsecutive = 1
        }
  where
    key = (name, canonicalizeArgs args)

-- | Inspect trailing tool exchanges in @msgs@ since the last mutating call and
-- intercept identical non-mutating calls (1+ after success, 2+ after failure).
detectRepeatFromMessages :: Text -> PyVal -> [PyVal] -> Maybe Text
detectRepeatFromMessages toolName parsedArgs msgs
  | isMutatingTool toolName = Nothing
  | rsLastKey finalState == Just targetKey && rsLastSucceeded finalState && rsConsecutive finalState >= 1 =
      Just
        ( "[Two-Stage Guard: Identical call to '"
            <> toolName
            <> "' was already executed with no intervening mutation. Do not repeat it; synthesize your answer directly.]"
        )
  | rsLastKey finalState == Just targetKey && not (rsLastSucceeded finalState) && rsConsecutive finalState >= 2 =
      Just
        ( "[Two-Stage Guard: Identical call to '"
            <> toolName
            <> "' already failed twice with no intervening mutation. Do not repeat it; synthesize your answer or report the blocker directly.]"
        )
  | otherwise = Nothing
  where
    targetKey = (toolName, canonicalizeArgs parsedArgs)
    toolResultsById :: Map.Map Text Bool
    toolResultsById = foldl' collectResult Map.empty msgs
      where
        collectResult acc m
          | isToolMsg m
          , Just cid <- toolMsgCallId m =
              Map.insert cid (isToolResultSuccess (extractMessageText m)) acc
          | otherwise = acc

    finalState = walk emptyRepeatState msgs

    walk :: RepeatState -> [PyVal] -> RepeatState
    walk !rs [] = rs
    walk !rs (m : rest)
      | isRole "assistant" m =
          case get "tool_calls" m of
            Just (PList tcs@(_ : _)) ->
              let (adjTools, _) = span isToolMsg rest
                  rs' = foldl' applyCall rs (zip [0 :: Int ..] tcs)
                  applyCall !st (idx, tc) = case extractToolCall tc of
                    Nothing -> st
                    Just (cName, cArgs, mCid) ->
                      let succeeded = case mCid >>= (`Map.lookup` toolResultsById) of
                            Just ok -> ok
                            Nothing -> case drop idx adjTools of
                              (tm : _) -> isToolResultSuccess (extractMessageText tm)
                              [] -> True
                       in recordCall st cName cArgs succeeded
               in walk rs' rest
            _ -> walk emptyRepeatState rest
      | otherwise = walk rs rest

    extractToolCall :: PyVal -> Maybe (Text, PyVal, Maybe Text)
    extractToolCall tc = do
      fn <- get "function" tc
      PStr rawName <- get "name" fn
      let name = T.strip rawName
      if T.null name
        then Nothing
        else do
          let argsVal = case get "arguments" fn of
                Just (PStr s) -> fromMaybe (PStr s) (loadsT s)
                Just v -> v
                Nothing -> obj []
              mCid = case get "id" tc <|> get "call_id" tc of
                Just (PStr cid) | not (T.null (T.strip cid)) -> Just (T.strip cid)
                _ -> Nothing
          pure (name, argsVal, mCid)

-- | Whether a reply contains a CLM @[call NAME ARGUMENTS]@ line.
hasTextCall :: Text -> Bool
hasTextCall t = any isCall (T.lines t)
  where
    isCall l0 =
      let l = T.strip l0
       in case T.stripPrefix "[call " l of
            Just rest ->
              let (name, args) = T.break (== ' ') rest
               in not (T.null name)
                    && T.all (\c -> c == '_' || c == '-' || c == '.' || isAsciiAlphaNum c) name
                    && "]" `T.isSuffixOf` args
                    && T.length args > 2
            Nothing -> False
    isAsciiAlphaNum c = isAsciiLower c || isAsciiUpper c || isDigit c

-- | Detect leaked tool calls in Stage 2a replies: either @[call NAME ...]@
-- lines or raw/fenced/inline JSON dicts whose @"name"@/@"tool"@ matches a known
-- tool and carry a dict @"arguments"@/@"args"@/@"params"@/@"input"@ payload.
hasLeakedToolJson :: [Text] -> Text -> Bool
hasLeakedToolJson toolNames txt =
  hasTextCall txt || any (isLeakedToolDict toolNames) (extractJsonDicts txt)

extractJsonDicts :: Text -> [[(Text, PyVal)]]
extractJsonDicts = go
  where
    go t =
      let (_, rest) = T.break (== '{') t
       in if T.null rest
            then []
            else case scanBalancedObject rest of
              Just (candidate, after) ->
                case loadsT candidate of
                  Just (PDict kvs) -> kvs : go after
                  _ -> go (T.drop 1 rest)
              Nothing -> go (T.drop 1 rest)

scanBalancedObject :: Text -> Maybe (Text, Text)
scanBalancedObject txt = case T.uncons txt of
  Just ('{', rest) -> go 1 False False 1 rest
  _ -> Nothing
  where
    go :: Int -> Bool -> Bool -> Int -> Text -> Maybe (Text, Text)
    go !depth !inStr !escaped !len s = case T.uncons s of
      Nothing -> Nothing
      Just (c, s')
        | inStr ->
            if escaped
              then go depth True False (len + 1) s'
              else case c of
                '\\' -> go depth True True (len + 1) s'
                '"' -> go depth False False (len + 1) s'
                _ -> go depth True False (len + 1) s'
        | otherwise -> case c of
            '"' -> go depth True False (len + 1) s'
            '{' -> go (depth + 1) False False (len + 1) s'
            '}' ->
              if depth == 1
                then Just (T.splitAt (len + 1) txt)
                else go (depth - 1) False False (len + 1) s'
            _ -> go depth False False (len + 1) s'

isLeakedToolDict :: [Text] -> [(Text, PyVal)] -> Bool
isLeakedToolDict validTools kvs = case extractToolName kvs of
  Nothing -> False
  Just toolName ->
    let nameAllowed = null validTools || toolName `elem` validTools
     in nameAllowed && hasDictArgPayload kvs
  where
    extractToolName xs =
      lookupNonEmpty ["name", "tool", "tool_name"] xs <|> lookupFunction xs
    lookupNonEmpty [] _ = Nothing
    lookupNonEmpty (k : ks) xs = case lookup k xs of
      Just (PStr s) | not (T.null (T.strip s)) -> Just (T.strip s)
      _ -> lookupNonEmpty ks xs
    lookupFunction xs = case lookup "function" xs of
      Just (PStr s) | not (T.null (T.strip s)) -> Just (T.strip s)
      Just (PDict fnKvs) -> case lookup "name" fnKvs of
        Just (PStr s) | not (T.null (T.strip s)) -> Just (T.strip s)
        _ -> Nothing
      _ -> Nothing
    hasDictArgPayload xs =
      any (isDictPayload xs) argKeys
        || case lookup "function" xs of
          Just (PDict fnKvs) -> any (isDictPayload fnKvs) argKeys
          _ -> False
    isDictPayload xs k = case lookup k xs of
      Just (PDict _) -> True
      Just (PStr s) -> case loadsT (T.strip s) of
        Just (PDict _) -> True
        _ -> False
      _ -> False
    argKeys = ["arguments", "args", "params", "parameters", "input"]

-- | Parse a JSON object with defensive stripping of leading @\<think\>...@
-- blocks and markdown code fences (@```json ... ```@).
parseJsonObject :: Text -> Either Text PyVal
parseJsonObject raw =
  case parseRaw (T.strip raw) of
    Right v -> Right v
    Left err1 ->
      let cleaned = stripCodeFences (stripThinkPrefix (T.strip raw))
       in if cleaned == T.strip raw
            then Left err1
            else parseRaw cleaned
  where
    parseRaw t = case loads (TE.encodeUtf8 t) of
      Left e -> Left ("Invalid JSON: " <> T.pack e)
      Right v@(PDict _) -> Right v
      Right _ -> Left "Expected a JSON object"

    stripThinkPrefix t =
      if "<think>" `T.isPrefixOf` t
        then case T.breakOn "</think>" (T.drop 7 t) of
          (_, rest) | not (T.null rest) -> T.strip (T.drop 8 rest)
          _ -> t
        else t

    stripCodeFences t =
      if "```" `T.isPrefixOf` t
        then
          let afterOpen = T.drop 3 t
              body0 = case T.break (== '\n') afterOpen of
                (_, rest) | not (T.null rest) -> T.drop 1 rest
                _ -> afterOpen
              body1 = T.strip body0
              body2 =
                if "```" `T.isSuffixOf` body1
                  then T.strip (T.dropEnd 3 body1)
                  else body1
           in body2
        else t

buildStage1SystemPrompt :: Text -> Text -> Text
buildStage1SystemPrompt rubric catalog =
  T.intercalate "\n\n" $
    ["Select the single next action for the assistant."]
      <> ["Context guidelines:\n" <> rubric | not (T.null rubric)]
      <> [ "Available tools:\n" <> catalog
         , "Return a JSON object {\"next\": \"<action>\"}. Choose \"reply\" if you can answer the user directly or have no tool to call; otherwise choose the single best tool name from the list above."
         ]

-- | Execute one logical tool-enabled @ChatCompletions@ turn using the
-- two-stage structured-output adapter.
callModelTwoStage :: Runtime -> Transport -> Env -> Settings -> [PyVal] -> IO (Either LLMError CallResult)
callModelTwoStage rt tr env s msgs =
  case entries of
    [] -> runStage2a Nothing Nothing
    _ -> runStage1 0 Nothing stage1Msgs0
  where
    cfg = sTwoStage s
    entries = extractToolEntries (tscMaxCatalogLine cfg) (fromMaybe [] (sTools s))
    toolNames = map teName entries
    entryMap = Map.fromList [(teName e, e) | e <- entries]

    s1Schema = stage1Schema toolNames
    rubric = distillRoutingRubric (tscRoutingRubricMaxChars cfg) msgs
    catalog = renderStage1Catalog entries
    stage1Sys = buildStage1SystemPrompt rubric catalog
    stage1Window = trimSlidingWindow (tscWindowMessages cfg) msgs
    stage1Msgs0 = obj [("role", str "system"), ("content", str stage1Sys)] : stage1Window

    stage1Settings =
      s
        { sToolCalling = Monolithic
        , sTools = Nothing
        , sTemperature = Just 0.0
        , sResponseFormat = Just (jsonSchemaResponseFormat True "next_action" s1Schema)
        }

    stage2aSettings =
      s
        { sToolCalling = Monolithic
        , sTools = Nothing
        , sResponseFormat = Nothing
        }

    sendSingleChat :: Settings -> [PyVal] -> IO (Either LLMError CallResult)
    sendSingleChat s' msgs' =
      let hr0 = Chat.chatRequest s' msgs'
          hr = hr0 {hrBody = fmap (\b -> if get "tools" b == Just PNull then delete "tools" b else b) (hrBody hr0)}
       in sdkSend rt tr hr chatTimeouts >>= \case
            Left e -> pure (Left e)
            Right resp -> case loads (rBody resp) of
              Left _ -> pure (Left (ApiError "Invalid JSON in response body"))
              Right v
                | responseInvalid ChatCompletions v -> pure (Right (CallInvalid v))
                | otherwise ->
                    outcomeOf (eUuidHex env) ChatCompletions v >>= \case
                      Left e -> pure (Left (LocalError "RuntimeError" e))
                      Right o -> pure (Right (CallOk o v))

    runStage1 :: Int -> Maybe Usage -> [PyVal] -> IO (Either LLMError CallResult)
    runStage1 !attempt accUsage curMsgs =
      sendSingleChat stage1Settings curMsgs >>= \case
        Left e -> pure (Left e)
        Right inv@(CallInvalid _) -> pure (Right inv)
        Right (CallOk o _) -> do
          let accUsage' = combineUsage accUsage (oUsage o)
              txt = extractMessageText (oMessage o)
              parsedAction = do
                val <- parseJsonObject txt
                case validateSchema s1Schema val of
                  Just err -> Left err
                  Nothing -> case get "next" val of
                    Just (PStr act) -> Right act
                    _ -> Left "Missing string field 'next'"
          case parsedAction of
            Right "reply" -> runStage2a accUsage' Nothing
            Right act
              | Just entry <- Map.lookup act entryMap -> runStage2b accUsage' entry
              | otherwise -> retryOrFallbackStage1 attempt accUsage' curMsgs txt ("Unknown action '" <> act <> "'")
            Left err -> retryOrFallbackStage1 attempt accUsage' curMsgs txt err

    retryOrFallbackStage1 attempt accUsage curMsgs rawTxt err
      | attempt < 1 =
          let allowedList = T.intercalate ", " ("reply" : filter (/= "reply") toolNames)
              correction =
                "Invalid selection ("
                  <> err
                  <> "). Return JSON {\"next\": \"<value>\"} where <value> is one of: "
                  <> allowedList
                  <> "."
              curMsgs' =
                curMsgs
                  <> [ obj [("role", str "assistant"), ("content", str rawTxt)]
                     , obj [("role", str "user"), ("content", str correction)]
                     ]
           in runStage1 (attempt + 1) accUsage curMsgs'
      | otherwise = runStage2a accUsage Nothing

    runStage2a :: Maybe Usage -> Maybe Text -> IO (Either LLMError CallResult)
    runStage2a initUsage mNudge =
      let baseMsgs = case mNudge of
            Nothing -> msgs
            Just nudge -> msgs <> [obj [("role", str "user"), ("content", str nudge)]]
          maxRetries = max 0 (tscLeakedReplyRetries cfg)
          go !attempt accUsage curMsgs =
            sendSingleChat stage2aSettings curMsgs >>= \case
              Left e -> pure (Left e)
              Right inv@(CallInvalid _) -> pure (Right inv)
              Right (CallOk o raw) -> do
                let accUsage' = combineUsage accUsage (oUsage o)
                    txt = extractMessageText (oMessage o)
                if hasLeakedToolJson toolNames txt && attempt < maxRetries
                  then
                    let curMsgs' =
                          curMsgs
                            <> [ obj [("role", str "assistant"), ("content", str txt)]
                               , obj
                                   [ ("role", str "user")
                                   , ("content", str "Do not write tool calls as JSON or `[call ...]` in your reply. Answer the user directly in plain text.")
                                   ]
                               ]
                     in go (attempt + 1) accUsage' curMsgs'
                  else pure (Right (CallOk (o {oUsage = accUsage'}) raw))
       in go 0 initUsage baseMsgs

    runStage2b :: Maybe Usage -> ToolEntry -> IO (Either LLMError CallResult)
    runStage2b initUsage entry =
      let paramSchema = normalizeToolParamSchema (teParameters entry)
          schemaName = stage2bSchemaName (teName entry)
          descPart = if T.null (teDescription entry) then "" else " (" <> teDescription entry <> ")"
          directive =
            "Now produce the JSON arguments object for tool '"
              <> teName entry
              <> "'"
              <> descPart
              <> ". Match the required schema exactly."
          baseMsgs = msgs <> [obj [("role", str "user"), ("content", str directive)]]
          stage2bSettings =
            s
              { sToolCalling = Monolithic
              , sTools = Nothing
              , sTemperature = Just 0.0
              , sResponseFormat = Just (jsonSchemaResponseFormat False schemaName paramSchema)
              }
          maxRetries = max 0 (tscValidationRetries cfg)
          go !attempt accUsage curMsgs =
            sendSingleChat stage2bSettings curMsgs >>= \case
              Left e -> pure (Left e)
              Right inv@(CallInvalid _) -> pure (Right inv)
              Right (CallOk o raw) -> do
                let accUsage' = combineUsage accUsage (oUsage o)
                    txt = extractMessageText (oMessage o)
                    validated = do
                      val <- parseJsonObject txt
                      case validateSchema paramSchema val of
                        Just err -> Left err
                        Nothing -> Right val
                case validated of
                  Right parsedArgs ->
                    case detectRepeatFromMessages (teName entry) parsedArgs msgs of
                      Just repeatNudge -> runStage2a accUsage' (Just repeatNudge)
                      Nothing -> do
                        let tc =
                              obj
                                [ ("id", PNull)
                                , ("type", str "function")
                                , ( "function"
                                  , obj
                                      [ ("name", str (teName entry))
                                      , ("arguments", str (dumpsUnicode parsedArgs))
                                      ]
                                  )
                                ]
                            asst = Assistant PNull [tc] PNull PNull PNull PNull
                        msg <- buildAssistantMessage (eUuidHex env) asst (str "tool_calls")
                        pure (Right (CallOk (Outcome (str "tool_calls") (str "tool_calls") accUsage' msg) raw))
                  Left err
                    | attempt < maxRetries ->
                        let repair =
                              "Invalid arguments for '"
                                <> teName entry
                                <> "': "
                                <> err
                                <> "\nReturn a corrected JSON object matching the schema."
                            curMsgs' =
                              curMsgs
                                <> [ obj [("role", str "assistant"), ("content", str txt)]
                                   , obj [("role", str "user"), ("content", str repair)]
                                   ]
                         in go (attempt + 1) accUsage' curMsgs'
                    | otherwise ->
                        let fallbackNudge =
                              "Tool call to '"
                                <> teName entry
                                <> "' failed argument validation ("
                                <> err
                                <> "). Respond directly to the user or explain what is missing without emitting raw tool JSON."
                         in runStage2a accUsage' (Just fallbackNudge)
       in go 0 initUsage baseMsgs
