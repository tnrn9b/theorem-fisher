-- | OpenAI chat completions, as @run_agent.py@ sends them to OpenRouter,
-- the API-key providers and custom endpoints.
module Fisher.LLM.Chat
  ( chatRequest
  , chatHeaders
  , buildBody
  , supportsReasoningExtraBody
  , openRouterHeaders
  , fisherReferer
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Fisher.LLM.Types
import Fisher.Py.Value

-- | The app attribution OpenRouter reads. Upstream sent its own site as
-- the referer; Fisher sends a neutral value of its own (a reserved
-- domain, until Fisher has a site), and the title.
fisherReferer :: Text
fisherReferer = "https://fisher.invalid"

openRouterHeaders :: [(Text, Text)]
openRouterHeaders =
  [ ("http-referer", fisherReferer)
  , ("x-openrouter-categories", "productivity,cli-agent")
  , ("x-openrouter-title", "Fisher Agent") ]

-- | The OpenAI SDK's headers plus the client's @default_headers@
-- (@run_agent.py:515-526@).
chatHeaders :: Text -> Text -> [(Text, Text)]
chatHeaders baseUrl key =
  [("accept", "application/json"), ("authorization", "Bearer " <> key), ("content-type", "application/json")]
    <> extra
  where
    low = T.toLower baseUrl
    extra
      | "openrouter" `T.isInfixOf` low = openRouterHeaders
      | "api.kimi.com" `T.isInfixOf` low = [("user-agent", "KimiCLI/1.3")]
      | otherwise = []

-- | @_supports_reasoning_extra_body@.
supportsReasoningExtraBody :: Text -> Text -> Bool
supportsReasoningExtraBody baseUrl model
  | not ("openrouter" `T.isInfixOf` low) = False
  | "api.mistral.ai" `T.isInfixOf` low = False
  | otherwise = any (`T.isPrefixOf` T.toLower model) ["deepseek/", "anthropic/", "openai/", "x-ai/", "google/gemini-2", "qwen/qwen3"]
  where
    low = T.toLower baseUrl

-- | The JSON body: @_build_api_kwargs@ with @extra_body@ merged in and the
-- SDK-only @timeout@ dropped.
buildBody :: Settings -> [PyVal] -> PyVal
buildBody s msgs =
  let needs = any needsSanitizing msgs
      sanitized = if needs then map scrub msgs else msgs
      low = T.toLower (sBaseUrl s)
      r = sRouting s
      prefs =
        [("only", PList (map str (rOnly r))) | not (null (rOnly r))]
          <> [("ignore", PList (map str (rIgnore r))) | not (null (rIgnore r))]
          <> [("order", PList (map str (rOrder r))) | not (null (rOrder r))]
          <> [("sort", str x) | Just x <- [rSort r], not (T.null x)]
          <> [("require_parameters", PBool True) | rRequireParameters r]
          <> [("data_collection", str x) | Just x <- [rDataCollection r], not (T.null x)]
      isOpenRouter = "openrouter" `T.isInfixOf` low
      maxTok = case sMaxTokens s of
        Just n
          | "api.openai.com" `T.isInfixOf` low && not ("openrouter" `T.isInfixOf` low) -> [("max_completion_tokens", PInt n)]
          | otherwise -> [("max_tokens", PInt n)]
        Nothing -> []
      hasResponseFormat = case sResponseFormat s of
        Just _ -> True
        Nothing -> False
      reasoning
        | hasResponseFormat = []
        | supportsReasoningExtraBody (sBaseUrl s) (sModel s) = case sReasoning s of
            Just rc -> [("reasoning", rc)]
            Nothing -> [("reasoning", obj [("enabled", PBool True), ("effort", str "medium")])]
        | otherwise = []
      extra =
        [("provider", obj prefs) | not (null prefs), isOpenRouter]
          <> reasoning
      toolsField = case sResponseFormat s of
        Just _ -> case sTools s of
          Just ts@(_ : _) -> [("tools", PList ts)]
          _ -> []
        Nothing ->
          let tools = case sTools s of
                Just ts@(_ : _) -> PList ts
                _ -> PNull
           in [("tools", tools)]
      tempField = [("temperature", PFloat t) | Just t <- [sTemperature s]]
      rfField = [("response_format", rf) | Just rf <- [sResponseFormat s]]
   in obj ([("model", str (sModel s)), ("messages", PList sanitized)] <> toolsField <> maxTok <> tempField <> rfField <> extra)
  where
    needsSanitizing m =
      has "codex_reasoning_items" m
        || case get "tool_calls" m of
          Just (PList tcs) -> any (\tc -> has "call_id" tc || has "response_item_id" tc) tcs
          _ -> False
    scrub m@(PDict _) =
      let m' = delete "codex_reasoning_items" m
       in case get "tool_calls" m' of
            Just (PList tcs) -> set "tool_calls" (PList [delete "response_item_id" (delete "call_id" tc) | tc <- tcs]) m'
            _ -> m'
    scrub m = m

chatRequest :: Settings -> [PyVal] -> HttpReq
chatRequest s msgs =
  let base = T.dropWhileEnd (== '/') (sBaseUrl s)
   in HttpReq "POST" (base <> "/chat/completions") (chatHeaders (sBaseUrl s) (sApiKey s)) (Just (buildBody s msgs)) False
