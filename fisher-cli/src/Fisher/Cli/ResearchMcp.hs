-- | @fisher research-mcp@: stdio JSON-RPC 2.0 MCP server exposing Theorem
-- Fisher's provenance-locked Knowledge Graph and forensic formal-proof claim
-- minting to Claude Code, Antigravity, OpenCode, Codex, and native Fisher.
module Fisher.Cli.ResearchMcp
  ( ResearchMcpOpts (..)
  , researchMcpOptsParser
  , researchMcpTools
  , handleResearchMcpMessage
  , serveResearchMcp
  , researchMcpMain
  ) where

import Control.Exception (SomeException, try)
import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, toJSON, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import Options.Applicative (Parser, help, long, metavar, optional, strOption)
import System.Directory (getCurrentDirectory)
import System.IO (BufferMode (..), Handle, hIsEOF, hSetBinaryMode, hSetBuffering, stdin, stdout)

import Fisher.Knowledge
import Fisher.Paths (ensureFisherHome)
import Fisher.Search.Forensics
  ( ForensicsGraph (..)
  , ForensicsNode (..)
  , TrustCone (..)
  , analyzePath
  , computeTrustCone
  , resolveNodeId
  )

data ResearchMcpOpts = ResearchMcpOpts
  { rmoDbPath :: !(Maybe FilePath)
  , rmoWorkspace :: !(Maybe FilePath)
  }
  deriving (Eq, Show)

researchMcpOptsParser :: Parser ResearchMcpOpts
researchMcpOptsParser =
  ResearchMcpOpts
    <$> optional (strOption (long "db" <> metavar "PATH" <> help "Knowledge Graph SQLite DB path (default: <FISHER_HOME>/knowledge.sqlite)"))
    <*> optional (strOption (long "workspace" <> metavar "DIR" <> help "Workspace root for file verification (default: current directory)"))

negotiateVersion :: Maybe Text -> Text
negotiateVersion = \case
  Just v | v `elem` ["2024-11-05", "2025-03-26", "2025-06-18", "2025-11-25"] -> v
  _ -> "2025-11-25"

researchMcpTools :: [Value]
researchMcpTools =
  [ toolDef
      "get_claims"
      "Query claims from the workspace Knowledge Graph. Pass either natural-language `query` (relevance-ranked) OR exact structural filters (`claim_ids`, `knowledge_type`, `task_id`, `session_id`, `content_pattern`, `minimum_recall_priority`, `degree`). Never combine `query` with structural filters."
      ( object
          [ "type" .= ("object" :: Text)
          , "properties"
              .= object
                [ "query" .= object ["type" .= ("string" :: Text), "description" .= ("Natural-language search query (mutually exclusive with filters)" :: Text)]
                , "claim_ids" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                , "knowledge_type" .= object ["type" .= ("string" :: Text), "enum" .= (["evidence", "finding", "figure", "live_data", "formal_proof"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                , "session_id" .= object ["type" .= ("string" :: Text)]
                , "content_pattern" .= object ["type" .= ("string" :: Text)]
                , "minimum_recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "degree" .= object ["type" .= ("integer" :: Text), "description" .= ("DAG expansion hops: 0, 1, or -1 for full provenance cone" :: Text)]
                ]
          ]
      )
  , toolDef
      "capture_file_evidence"
      "Capture one or more exact verbatim spans from workspace text files as a verified `evidence` claim. Rejects any quote not appearing verbatim and uniquely in the file."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["title", "sources"] :: [Text])
          , "properties"
              .= object
                [ "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                , "sources"
                    .= object
                      [ "type" .= ("array" :: Text)
                      , "minItems" .= (1 :: Int)
                      , "items"
                          .= object
                            [ "type" .= ("object" :: Text)
                            , "required" .= (["file_path", "content"] :: [Text])
                            , "properties"
                                .= object
                                  [ "file_path" .= object ["type" .= ("string" :: Text)]
                                  , "content" .= object ["type" .= ("string" :: Text)]
                                  , "page" .= object ["type" .= ("integer" :: Text)]
                                  ]
                            ]
                      ]
                ]
          ]
      )
  , toolDef
      "capture_figure_file"
      "Capture a workspace image/SVG figure file as a `figure` claim. Pass `claim_id` to revise an existing figure claim in place while keeping its revision history and `[[figure:C-...]]` citations."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["title", "file_path"] :: [Text])
          , "properties"
              .= object
                [ "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "file_path" .= object ["type" .= ("string" :: Text)]
                , "description" .= object ["type" .= ("string" :: Text)]
                , "claim_id" .= object ["type" .= ("string" :: Text)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                ]
          ]
      )
  , toolDef
      "capture_formal_proof"
      "Run Theorem Fisher's static Lean 4 proof forensics on `path` for `--target` `declaration` and mint a verified `formal_proof` claim recording file SHA-256, transitive axioms, sorries, and integrity flags."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["path", "declaration"] :: [Text])
          , "properties"
              .= object
                [ "path" .= object ["type" .= ("string" :: Text), "description" .= ("Lean 4 file or Lake project path" :: Text)]
                , "declaration" .= object ["type" .= ("string" :: Text), "description" .= ("Target theorem/declaration name" :: Text)]
                , "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                ]
          ]
      )
  , toolDef
      "add_finding"
      "Add a synthesized `finding` claim backed by >=2 distinct existing claim IDs, or 1 canonical `live_data`/`formal_proof` claim ID. State what the evidence implies, not just raw values."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["title", "content", "sources"] :: [Text])
          , "properties"
              .= object
                [ "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "content" .= object ["type" .= ("string" :: Text)]
                , "sources" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)], "description" .= ("Backing claim IDs (e.g. ['C-...'])" :: Text)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "task_id" .= object ["type" .= ("string" :: Text)]
                ]
          ]
      )
  , toolDef
      "update_finding"
      "Revise an existing finding's text/title/priority, append additional backing sources (existing sources are never removed), or link non-causal `add_related_ids`."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["claim_id"] :: [Text])
          , "properties"
              .= object
                [ "claim_id" .= object ["type" .= ("string" :: Text)]
                , "title" .= object ["type" .= ("string" :: Text), "maxLength" .= (80 :: Int)]
                , "content" .= object ["type" .= ("string" :: Text)]
                , "recall_priority" .= object ["type" .= ("string" :: Text), "enum" .= (["low", "medium", "high"] :: [Text])]
                , "add_sources" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                , "add_related_ids" .= object ["type" .= ("array" :: Text), "items" .= object ["type" .= ("string" :: Text)]]
                ]
          ]
      )
  , toolDef
      "delete_finding"
      "Delete a finding from the Knowledge Graph. Fails if other findings depend on it unless `force: true`."
      ( object
          [ "type" .= ("object" :: Text)
          , "required" .= (["claim_id"] :: [Text])
          , "properties"
              .= object
                [ "claim_id" .= object ["type" .= ("string" :: Text)]
                , "force" .= object ["type" .= ("boolean" :: Text)]
                ]
          ]
      )
  ]
  where
    toolDef name desc schema =
      object
        [ "name" .= (name :: Text)
        , "description" .= (desc :: Text)
        , "inputSchema" .= schema
        ]

-- | Handle a single decoded JSON-RPC 2.0 request against @KnowledgeStore@.
-- Returns @Nothing@ for notifications that expect no reply.
handleResearchMcpMessage :: KnowledgeStore -> Value -> IO (Maybe Value)
handleResearchMcpMessage ks (Object msg) =
  case (KM.lookup "id" msg, KM.lookup "method" msg) of
    (Just rid, Just (String method)) -> do
      let params = case KM.lookup "params" msg of
            Just (Object o) -> o
            _ -> KM.empty
      resp <- case method of
        "initialize" ->
          let offered = case KM.lookup "protocolVersion" params of
                Just (String v) -> Just v
                _ -> Nothing
           in pure $
                okResp
                  rid
                  ( object
                      [ "protocolVersion" .= negotiateVersion offered
                      , "capabilities" .= object ["tools" .= object []]
                      , "serverInfo" .= object ["name" .= ("fisher-research" :: Text), "version" .= ("0.2.0" :: Text)]
                      , "instructions" .= ("Theorem Fisher provenance-locked Knowledge Graph MCP server. Record verbatim file evidence, figures, formal proof trust cones, and synthesized findings with C-<hex> claim IDs." :: Text)
                      ]
                  )
        "ping" -> pure (okResp rid (object []))
        "tools/list" -> pure (okResp rid (object ["tools" .= researchMcpTools]))
        "prompts/list" -> pure (okResp rid (object ["prompts" .= ([] :: [Value])]))
        "resources/list" -> pure (okResp rid (object ["resources" .= ([] :: [Value])]))
        "resources/templates/list" -> pure (okResp rid (object ["resourceTemplates" .= ([] :: [Value])]))
        "tools/call" -> do
          let tName = getStr "name" params
              tArgs = case KM.lookup "arguments" params of
                Just (Object o) -> o
                _ -> KM.empty
          res <- dispatchTool ks tName tArgs
          pure (okResp rid res)
        other ->
          pure $
            object
              [ "jsonrpc" .= ("2.0" :: Text)
              , "id" .= rid
              , "error" .= object ["code" .= (-32601 :: Int), "message" .= ("Method not found" :: Text), "data" .= other]
              ]
      pure (Just resp)
    _ -> pure Nothing
handleResearchMcpMessage _ _ = pure Nothing

okResp :: Value -> Value -> Value
okResp rid r = object ["jsonrpc" .= ("2.0" :: Text), "id" .= rid, "result" .= r]

toolOk :: Value -> Value
toolOk payload =
  object
    [ "content" .= [object ["type" .= ("text" :: Text), "text" .= TE.decodeUtf8 (BL.toStrict (encode payload))]]
    , "isError" .= False
    ]

toolErr :: Text -> Value
toolErr msg =
  object
    [ "content" .= [object ["type" .= ("text" :: Text), "text" .= msg]]
    , "isError" .= True
    ]

getStr :: KM.Key -> KM.KeyMap Value -> Text
getStr k o = case KM.lookup k o of
  Just (String s) -> s
  _ -> ""

getMaybeStr :: KM.Key -> KM.KeyMap Value -> Maybe Text
getMaybeStr k o = case KM.lookup k o of
  Just (String s) | not (T.null (T.strip s)) -> Just s
  _ -> Nothing

getStrList :: KM.Key -> KM.KeyMap Value -> [Text]
getStrList k o = case KM.lookup k o of
  Just (Array arr) -> [s | String s <- V.toList arr]
  _ -> []

getInt :: KM.Key -> Int -> KM.KeyMap Value -> Int
getInt k defVal o = case KM.lookup k o of
  Just (Number n) -> round n
  _ -> defVal

getBool :: KM.Key -> Bool -> KM.KeyMap Value -> Bool
getBool k defVal o = case KM.lookup k o of
  Just (Bool b) -> b
  _ -> defVal

parsePrioArg :: RecallPriority -> KM.KeyMap Value -> Either Text RecallPriority
parsePrioArg defP o = case getMaybeStr "recall_priority" o of
  Nothing -> Right defP
  Just p -> parseRecallPriority p

dispatchTool :: KnowledgeStore -> Text -> KM.KeyMap Value -> IO Value
dispatchTool ks name args = case name of
  "get_claims" -> do
    let eKind = maybe (Right Nothing) (fmap Just . parseKnowledgeType) (getMaybeStr "knowledge_type" args)
        ePrio = maybe (Right Nothing) (fmap Just . parseRecallPriority) (getMaybeStr "minimum_recall_priority" args)
        mIds = case KM.lookup "claim_ids" args of
          Just (Array arr) -> Just [ClaimId s | String s <- V.toList arr]
          _ -> Nothing
    case (eKind, ePrio) of
      (Left e, _) -> pure (toolErr e)
      (_, Left e) -> pure (toolErr e)
      (Right mk, Right mp) -> do
        let q =
              ClaimQuery
                { cqQuery = getMaybeStr "query" args
                , cqClaimIds = mIds
                , cqKind = mk
                , cqTaskId = getMaybeStr "task_id" args
                , cqSessionId = getMaybeStr "session_id" args
                , cqContentPattern = getMaybeStr "content_pattern" args
                , cqMinPriority = mp
                , cqDegree = getInt "degree" 0 args
                }
        queryClaims ks q >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "capture_file_evidence" ->
    case parsePrioArg RpLow args of
      Left e -> pure (toolErr e)
      Right prio -> do
        let title = getStr "title" args
            mTask = getMaybeStr "task_id" args
            srcs = case KM.lookup "sources" args of
              Just (Array arr) -> mapMaybe parseSpan (V.toList arr)
              _ -> []
        captureFileEvidence ks title srcs prio mTask Nothing >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "capture_figure_file" ->
    case parsePrioArg RpMedium args of
      Left e -> pure (toolErr e)
      Right prio -> do
        let title = getStr "title" args
            fp = T.unpack (getStr "file_path" args)
            mDesc = getMaybeStr "description" args
            mCid = ClaimId <$> getMaybeStr "claim_id" args
            mTask = getMaybeStr "task_id" args
        captureFigureFile ks title fp mDesc prio mCid mTask Nothing >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "capture_formal_proof" ->
    case parsePrioArg RpHigh args of
      Left e -> pure (toolErr e)
      Right prio -> do
        let path0 = T.unpack (getStr "path" args)
            decl0 = getStr "declaration" args
            mTask = getMaybeStr "task_id" args
        eg <- analyzePath path0
        case eg of
          Left err -> pure (toolErr err)
          Right g ->
            case resolveNodeId g decl0 of
              Nothing -> pure (toolErr ("Declaration not found in " <> T.pack path0 <> ": " <> decl0))
              Just nid ->
                case computeTrustCone g nid of
                  Nothing -> pure (toolErr ("Could not compute trust cone for " <> nid))
                  Just tc -> do
                    let proofFile = maybe path0 fnFile (Map.lookup nid (fgNodes g))
                        flags =
                          ["unsafe:" <> u | u <- tcUnsafes tc]
                            <> ["native_decide:" <> n | n <- tcNativeDecides tc]
                            <> ["classical:" <> c | c <- tcClassicals tc]
                            <> ["alias_def:" <> k | (k, _) <- tcAliasDefs tc]
                        title = fromMaybe (T.take 80 ("Lean 4 trust cone: " <> tcTarget tc)) (getMaybeStr "title" args)
                        summary =
                          "Lean 4 forensic trust cone for "
                            <> tcTarget tc
                            <> ": "
                            <> T.pack (show (tcReachableCount tc))
                            <> " reachable decls, "
                            <> T.pack (show (length (tcSorries tc)))
                            <> " sorries, "
                            <> T.pack (show (length (tcAxioms tc)))
                            <> " axioms, "
                            <> T.pack (show (length flags))
                            <> " flags."
                        inp =
                          FormalProofInput
                            { fpiProver = "lean4"
                            , fpiDeclaration = tcTarget tc
                            , fpiFilePath = proofFile
                            , fpiAxioms = tcAxioms tc
                            , fpiSorryCount = length (tcSorries tc)
                            , fpiFlags = flags
                            , fpiSummary = summary
                            }
                    captureFormalProof ks title inp prio mTask Nothing
                      >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "add_finding" ->
    case parsePrioArg RpMedium args of
      Left e -> pure (toolErr e)
      Right prio -> do
        let title = getStr "title" args
            content = getStr "content" args
            srcs = map ClaimId (extractSourceIds args)
            mTask = getMaybeStr "task_id" args
        addFinding ks title content srcs prio mTask Nothing >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "update_finding" -> do
    let ePrio = maybe (Right Nothing) (fmap Just . parseRecallPriority) (getMaybeStr "recall_priority" args)
    case ePrio of
      Left e -> pure (toolErr e)
      Right mPrio -> do
        let cid = ClaimId (getStr "claim_id" args)
            mTitle = getMaybeStr "title" args
            mContent = getMaybeStr "content" args
            addSrcs = map ClaimId (getStrList "add_sources" args)
            addRel = map ClaimId (getStrList "add_related_ids" args)
        updateFinding ks cid mTitle mContent mPrio addSrcs addRel >>= pure . either (toolErr . unKnowledgeError) (toolOk . toJSON)
  "delete_finding" -> do
    let cid = ClaimId (getStr "claim_id" args)
        force = getBool "force" False args
    deleteFinding ks cid force
      >>= pure . either (toolErr . unKnowledgeError) (\ok -> toolOk (object ["deleted" .= ok, "claim_id" .= cid]))
  other -> pure (toolErr ("Unknown fisher-research tool: " <> other))

parseSpan :: Value -> Maybe FileSpanInput
parseSpan (Object o) = do
  fp <- getMaybeStr "file_path" o
  q <- case KM.lookup "content" o of
    Just (String s) -> Just s
    _ -> Nothing
  let pg = case KM.lookup "page" o of
        Just (Number n) -> Just (round n)
        _ -> Nothing
  pure (FileSpanInput (T.unpack fp) q pg)
parseSpan _ = Nothing

-- | Accept either plain string IDs (@["C-..."]@) or objects
-- (@[{"source_type":"claim","source_claim_id":"C-..."}]@).
extractSourceIds :: KM.KeyMap Value -> [Text]
extractSourceIds o = case KM.lookup "sources" o of
  Just (Array arr) -> mapMaybe pick (V.toList arr)
  _ -> []
  where
    pick (String s) = Just s
    pick (Object so) = getMaybeStr "source_claim_id" so
    pick _ = Nothing

-- | Serve JSON-RPC 2.0 messages line-by-line until EOF on @hin@.
serveResearchMcp :: KnowledgeStore -> Handle -> Handle -> IO ()
serveResearchMcp ks hin hout = do
  hSetBinaryMode hin True
  hSetBinaryMode hout True
  hSetBuffering hout NoBuffering
  loop
  where
    loop = do
      eof <- hIsEOF hin
      if eof
        then pure ()
        else do
          rLine <- try @SomeException (BS.hGetLine hin)
          case rLine of
            Left _ -> pure ()
            Right raw -> do
              let trimmed = BC.strip raw
              if BS.null trimmed
                then loop
                else do
                  case eitherDecodeStrict trimmed of
                    Left err ->
                      let errResp =
                            object
                              [ "jsonrpc" .= ("2.0" :: Text)
                              , "id" .= Null
                              , "error" .= object ["code" .= (-32700 :: Int), "message" .= ("Parse error" :: Text), "data" .= err]
                              ]
                       in BL.hPut hout (encode errResp <> "\n")
                    Right val -> do
                      mReply <- handleResearchMcpMessage ks val
                      case mReply of
                        Just rep -> BL.hPut hout (encode rep <> "\n")
                        Nothing -> pure ()
                  loop

researchMcpMain :: ResearchMcpOpts -> IO ()
researchMcpMain opts = do
  fisherHome <- ensureFisherHome
  cwd <- getCurrentDirectory
  let dbPath = fromMaybe (defaultKnowledgeDbPath fisherHome) (rmoDbPath opts)
      wsRoot = fromMaybe cwd (rmoWorkspace opts)
  withKnowledgeStore dbPath wsRoot $ \ks -> serveResearchMcp ks stdin stdout
