{-# LANGUAGE BangPatterns #-}

-- | Pure worker-loop hygiene: canonical tool-call fingerprinting, mutating tool
-- classification, repeat-call circuit breaker, leaked tool-JSON detection, and
-- delta @\<guidance_refresh\>@ formatting.
--
-- This is a leaf module (it must not import "Fisher.Agent.Loop").
module Fisher.Agent.Hygiene
  ( CallKey (..)
  , defaultCosmeticKeys
  , canonicalizeArgs
  , canonicalCallKey
  , isMutatingTool
  , BreakerDecision (..)
  , RepeatBreaker (..)
  , emptyRepeatBreaker
  , checkRepeatBreaker
  , recordRepeatOutcome
  , isToolResultSuccess
  , hasTextCall
  , hasLeakedToolCall
  , leakedToolCallNote
  , formatGuidanceRefresh
  ) where

import Control.Applicative ((<|>))
import Data.List (sortOn)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Fisher.Py.Value (PyVal (..), dumpsUnicode, get, loads)

-- | Canonical fingerprint of a tool call for repeat detection.
data CallKey = CallKey
  { ckName :: !Text
  , ckCanonicalArgs :: !Text
  }
  deriving (Eq, Ord, Show)

-- | Argument keys ignored when canonicalizing tool-call arguments.
defaultCosmeticKeys :: [Text]
defaultCosmeticKeys = ["status"]

-- | Recursively strip cosmetic keys from dicts, sort dict keys
-- lexicographically, canonicalize nested lists/dicts, and serialize via
-- 'dumpsUnicode'.
canonicalizeArgs :: [Text] -> PyVal -> Text
canonicalizeArgs stripKeys = dumpsUnicode . canon
  where
    canon = \case
      PDict kvs ->
        let kept = [(k, canon v) | (k, v) <- kvs, k `notElem` stripKeys]
         in PDict (sortOn fst kept)
      PList xs -> PList (map canon xs)
      v -> v

-- | Compute the canonical 'CallKey' for a tool invocation.
canonicalCallKey :: [Text] -> Text -> PyVal -> CallKey
canonicalCallKey stripKeys name args =
  CallKey
    { ckName = name
    , ckCanonicalArgs = canonicalizeArgs stripKeys args
    }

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
  , "capture_file_evidence"
  , "capture_figure_file"
  , "capture_formal_proof"
  , "add_finding"
  , "update_finding"
  , "delete_finding"
  , "add_tasks"
  , "update_task"
  , "edit_planned_tasks"
  , "create_agent"
  , "update_task_group"
  , "define_table_metric"
  ]

-- | Whether a tool can mutate workspace, process, or persisted state and
-- therefore invalidates cached read/probe assumptions.
isMutatingTool :: Text -> Bool
isMutatingTool name = any matches mutatingToolPrefixes
  where
    matches base = case T.stripPrefix base name of
      Nothing -> False
      Just rest -> case T.uncons rest of
        Nothing -> True
        Just (c, _) -> c `elem` ['_', '-', '.', ':', '/']

-- | Decision produced by 'checkRepeatBreaker' before running a tool call.
data BreakerDecision
  = BreakerAllow
  | BreakerIntercept !Text
  deriving (Eq, Show)

-- | Pure state machine tracking consecutive identical non-mutating tool calls.
data RepeatBreaker = RepeatBreaker
  { rbLastKey :: !(Maybe CallKey)
  , rbLastSucceeded :: !Bool
  , rbConsecutiveCount :: !Int
  , rbStripKeys :: ![Text]
  }
  deriving (Eq, Show)

-- | Initial 'RepeatBreaker' state stripping 'defaultCosmeticKeys'.
emptyRepeatBreaker :: RepeatBreaker
emptyRepeatBreaker =
  RepeatBreaker
    { rbLastKey = Nothing
    , rbLastSucceeded = False
    , rbConsecutiveCount = 0
    , rbStripKeys = defaultCosmeticKeys
    }

-- | Check whether a tool call should proceed or be intercepted by the repeat
-- breaker. Mutating tools always pass through.
checkRepeatBreaker :: RepeatBreaker -> Text -> PyVal -> BreakerDecision
checkRepeatBreaker rb name args
  | isMutatingTool name = BreakerAllow
  | rbLastKey rb == Just key && rbLastSucceeded rb && rbConsecutiveCount rb >= 1 =
      BreakerIntercept
        ( "[Loop Hygiene: Identical call to '"
            <> name
            <> "' with the same arguments already succeeded with no intervening write/mutation. "
            <> "Do not repeat it; synthesize your answer or try a different strategy.]"
        )
  | rbLastKey rb == Just key && not (rbLastSucceeded rb) && rbConsecutiveCount rb >= 2 =
      BreakerIntercept
        ( "[Loop Hygiene: Identical call to '"
            <> name
            <> "' already failed twice with no intervening mutation. "
            <> "Pivot to a different approach or report the blocker.]"
        )
  | otherwise = BreakerAllow
  where
    key = canonicalCallKey (rbStripKeys rb) name args

-- | Update 'RepeatBreaker' after a tool invocation completes. Any mutating tool
-- resets the streak while preserving 'rbStripKeys'.
recordRepeatOutcome :: RepeatBreaker -> Text -> PyVal -> Bool -> RepeatBreaker
recordRepeatOutcome rb name args succeeded
  | isMutatingTool name = emptyRepeatBreaker {rbStripKeys = rbStripKeys rb}
  | rbLastKey rb == Just key && rbLastSucceeded rb == succeeded =
      rb {rbConsecutiveCount = rbConsecutiveCount rb + 1}
  | otherwise =
      rb
        { rbLastKey = Just key
        , rbLastSucceeded = succeeded
        , rbConsecutiveCount = 1
        }
  where
    key = canonicalCallKey (rbStripKeys rb) name args

loadsT :: Text -> Maybe PyVal
loadsT = either (const Nothing) Just . loads . TE.encodeUtf8

-- | Heuristic classifying a tool result string as successful when it does not
-- start with @"error"@ (case-insensitive) and does not decode to a JSON object
-- with a non-null @"error"@ key.
isToolResultSuccess :: Text -> Bool
isToolResultSuccess txt
  | "error" `T.isPrefixOf` T.toLower (T.strip txt) = False
  | Just val@(PDict _) <- loadsT txt = case get "error" val of
      Just PNull -> True
      Just _ -> False
      Nothing -> True
  | otherwise = True

-- | Whether a reply has a line that is a call in the context file's notation,
-- @[call NAME ARGUMENTS]@, which the model sometimes writes instead of calling.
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
    isAsciiAlphaNum c =
      (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9')

-- | Detect leaked tool calls written as CLM @[call NAME {...}]@ lines or as
-- raw/fenced/inline JSON tool-call objects in assistant text, while ignoring
-- plain prose JSON such as @{"name": "Theorem 1", "status": "open"}@.
hasLeakedToolCall :: [Text] -> Text -> Bool
hasLeakedToolCall validTools txt =
  hasTextCall txt || any (isLeakedToolDict validTools) (extractJsonDicts txt)

-- | Guidance injected when 'hasLeakedToolCall' triggers.
leakedToolCallNote :: Text
leakedToolCallNote =
  "[Your reply contains a tool call written as plain text/JSON instead of an actual tool invocation, so nothing ran. Invoke the tool using the tool-calling interface, or provide your final answer without raw tool-call JSON.]"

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

-- | Scan a balanced @{...@}@ object from text beginning with @'{'@,
-- tracking JSON string literals and backslash escapes.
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
    hasArgPayload kvs
      || ( not (null validTools)
             && toolName `elem` validTools
             && (all (`elem` toolCallKeys) (map fst kvs) || length kvs <= 4)
         )
  where
    toolCallKeys =
      [ "name"
      , "tool"
      , "tool_name"
      , "function"
      , "arguments"
      , "args"
      , "input"
      , "parameters"
      , "type"
      , "id"
      , "call_id"
      ]

extractToolName :: [(Text, PyVal)] -> Maybe Text
extractToolName kvs =
  lookupNonEmpty ["name", "tool", "tool_name"] kvs <|> lookupFunction kvs
  where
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

hasArgPayload :: [(Text, PyVal)] -> Bool
hasArgPayload kvs =
  any (`elem` argKeys) (map fst kvs)
    || case lookup "function" kvs of
      Just (PDict fnKvs) -> any (`elem` argKeys) (map fst fnKvs)
      _ -> False
  where
    argKeys = ["arguments", "args", "input", "parameters"]

-- | Format a delta @\<guidance_refresh section="..."\>@ block, trimming section
-- and body, escaping double quotes in @section@ as @&quot;@, and returning
-- 'Nothing' if either is empty.
formatGuidanceRefresh :: Text -> Text -> Maybe Text
formatGuidanceRefresh rawSection rawBody
  | T.null sec || T.null body = Nothing
  | otherwise =
      Just $
        "<guidance_refresh section=\""
          <> T.replace "\"" "&quot;" sec
          <> "\">\n"
          <> body
          <> "\n</guidance_refresh>"
  where
    sec = T.strip rawSection
    body = T.strip rawBody
