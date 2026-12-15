-- | Core types for Theorem Fisher's provenance-locked Knowledge Graph.
--
-- Claims carry stable @C-<12hex>@ IDs, strict provenance sources (never
-- raw unverified agent-supplied numbers), query-independent recall
-- priorities, non-causal related links, and revision history.
module Fisher.Knowledge.Types
  ( ClaimId (..)
  , KnowledgeType (..)
  , renderKnowledgeType
  , parseKnowledgeType
  , RecallPriority (..)
  , renderRecallPriority
  , parseRecallPriority
  , priorityRank
  , FileSpanInput (..)
  , FormalProofInput (..)
  , ClaimSource (..)
  , ClaimRevision (..)
  , ClaimRecord (..)
  , ClaimQuery (..)
  , defaultClaimQuery
  , QueryResult (..)
  , KnowledgeEdge (..)
  , KnowledgeGraphSnapshot (..)
  , KnowledgeError (..)
  , citationPill
  ) where

import Data.Aeson
  ( FromJSON (..)
  , FromJSONKey (..)
  , ToJSON (..)
  , ToJSONKey (..)
  , Value (..)
  , object
  , withObject
  , withText
  , (.:)
  , (.:?)
  , (.=)
  )
import qualified Data.Aeson.Types as AT
import Data.Map.Strict (Map)
import Data.Text (Text)
import qualified Data.Text as T

newtype ClaimId = ClaimId {unClaimId :: Text}
  deriving (Eq, Ord, Show)

instance ToJSON ClaimId where
  toJSON = String . unClaimId
  toEncoding = toEncoding . unClaimId

instance FromJSON ClaimId where
  parseJSON = withText "ClaimId" (pure . ClaimId)

instance ToJSONKey ClaimId where
  toJSONKey = AT.toJSONKeyText unClaimId

instance FromJSONKey ClaimId where
  fromJSONKey = AT.FromJSONKeyText ClaimId

-- | Render a markdown citation pill token for a claim, e.g. @[[claim:C-0123456789ab]]@.
citationPill :: ClaimId -> Maybe Text -> Text
citationPill (ClaimId cid) = \case
  Nothing -> "[[claim:" <> cid <> "]]"
  Just lbl | T.null (T.strip lbl) -> "[[claim:" <> cid <> "]]"
  Just lbl -> "[[claim:" <> cid <> ":" <> T.strip lbl <> "]]"

-- | Distinct knowledge kinds stored in the workspace graph.
data KnowledgeType
  = KtEvidence
  | KtFinding
  | KtFigure
  | KtLiveData
  | KtFormalProof
  deriving (Eq, Ord, Show, Enum, Bounded)

renderKnowledgeType :: KnowledgeType -> Text
renderKnowledgeType = \case
  KtEvidence -> "evidence"
  KtFinding -> "finding"
  KtFigure -> "figure"
  KtLiveData -> "live_data"
  KtFormalProof -> "formal_proof"

parseKnowledgeType :: Text -> Either Text KnowledgeType
parseKnowledgeType raw = case T.toLower (T.strip raw) of
  "evidence" -> Right KtEvidence
  "finding" -> Right KtFinding
  "figure" -> Right KtFigure
  "live_data" -> Right KtLiveData
  "live-data" -> Right KtLiveData
  "formal_proof" -> Right KtFormalProof
  "formal-proof" -> Right KtFormalProof
  other -> Left ("Unknown knowledge_type: " <> other <> " (expected evidence, finding, figure, live_data, or formal_proof)")

instance ToJSON KnowledgeType where
  toJSON = String . renderKnowledgeType

instance FromJSON KnowledgeType where
  parseJSON = withText "KnowledgeType" $ either (fail . T.unpack) pure . parseKnowledgeType

-- | Query-independent prior controlling how readily a claim enters context.
data RecallPriority = RpLow | RpMedium | RpHigh
  deriving (Eq, Ord, Show, Enum, Bounded)

renderRecallPriority :: RecallPriority -> Text
renderRecallPriority = \case
  RpLow -> "low"
  RpMedium -> "medium"
  RpHigh -> "high"

parseRecallPriority :: Text -> Either Text RecallPriority
parseRecallPriority raw = case T.toLower (T.strip raw) of
  "low" -> Right RpLow
  "medium" -> Right RpMedium
  "high" -> Right RpHigh
  other -> Left ("Unknown recall_priority: " <> other <> " (expected low, medium, or high)")

priorityRank :: RecallPriority -> Int
priorityRank = \case
  RpLow -> 0
  RpMedium -> 1
  RpHigh -> 2

instance ToJSON RecallPriority where
  toJSON = String . renderRecallPriority

instance FromJSON RecallPriority where
  parseJSON = withText "RecallPriority" $ either (fail . T.unpack) pure . parseRecallPriority

-- | Input payload for verbatim file-span evidence capture.
data FileSpanInput = FileSpanInput
  { fsiFilePath :: !FilePath
  , fsiContent :: !Text
  , fsiPage :: !(Maybe Int)
  }
  deriving (Eq, Show)

instance ToJSON FileSpanInput where
  toJSON x =
    object
      [ "file_path" .= fsiFilePath x
      , "content" .= fsiContent x
      , "page" .= fsiPage x
      ]

instance FromJSON FileSpanInput where
  parseJSON = withObject "FileSpanInput" $ \o ->
    FileSpanInput
      <$> o .: "file_path"
      <*> o .: "content"
      <*> o .:? "page"

-- | Input payload for recording a machine-checked / forensic proof claim.
data FormalProofInput = FormalProofInput
  { fpiProver :: !Text
  , fpiDeclaration :: !Text
  , fpiFilePath :: !FilePath
  , fpiAxioms :: ![Text]
  , fpiSorryCount :: !Int
  , fpiFlags :: ![Text]
  , fpiSummary :: !Text
  }
  deriving (Eq, Show)

instance ToJSON FormalProofInput where
  toJSON x =
    object
      [ "prover" .= fpiProver x
      , "declaration" .= fpiDeclaration x
      , "file_path" .= fpiFilePath x
      , "axioms" .= fpiAxioms x
      , "sorry_count" .= fpiSorryCount x
      , "flags" .= fpiFlags x
      , "summary" .= fpiSummary x
      ]

instance FromJSON FormalProofInput where
  parseJSON = withObject "FormalProofInput" $ \o ->
    FormalProofInput
      <$> o .: "prover"
      <*> o .: "declaration"
      <*> o .: "file_path"
      <*> o .: "axioms"
      <*> o .: "sorry_count"
      <*> o .: "flags"
      <*> o .: "summary"

-- | Verified provenance source attached to a claim.
data ClaimSource
  = CsClaim
      { csClaimId :: !ClaimId
      }
  | CsFileSpan
      { csFilePath :: !FilePath
      , csQuote :: !Text
      , csStartLine :: !(Maybe Int)
      , csEndLine :: !(Maybe Int)
      , csPage :: !(Maybe Int)
      }
  | CsFigureFile
      { csFigurePath :: !FilePath
      , csFigureSha256 :: !Text
      }
  | CsFormalProof
      { csProver :: !Text
      , csDeclaration :: !Text
      , csProofFile :: !FilePath
      , csProofFileSha256 :: !Text
      , csAxioms :: ![Text]
      , csSorryCount :: !Int
      , csFlags :: ![Text]
      }
  | CsRuntime
      { csRuntimeKind :: !Text
      , csRuntimeLabel :: !Text
      , csRuntimeValue :: !Value
      }
  deriving (Eq, Show)

instance ToJSON ClaimSource where
  toJSON = \case
    CsClaim cid ->
      object ["source_type" .= ("claim" :: Text), "source_claim_id" .= cid]
    CsFileSpan fp q sl el pg ->
      object
        [ "source_type" .= ("file_span" :: Text)
        , "file_path" .= fp
        , "content" .= q
        , "start_line" .= sl
        , "end_line" .= el
        , "page" .= pg
        ]
    CsFigureFile fp h ->
      object
        [ "source_type" .= ("figure_file" :: Text)
        , "file_path" .= fp
        , "sha256" .= h
        ]
    CsFormalProof prv decl fp h ax sor flg ->
      object
        [ "source_type" .= ("formal_proof" :: Text)
        , "prover" .= prv
        , "declaration" .= decl
        , "file_path" .= fp
        , "file_sha256" .= h
        , "axioms" .= ax
        , "sorry_count" .= sor
        , "flags" .= flg
        ]
    CsRuntime rk rl rv ->
      object
        [ "source_type" .= ("runtime" :: Text)
        , "kind" .= rk
        , "label" .= rl
        , "value" .= rv
        ]

instance FromJSON ClaimSource where
  parseJSON = withObject "ClaimSource" $ \o -> do
    st <- o .: "source_type" :: AT.Parser Text
    case st of
      "claim" -> CsClaim <$> o .: "source_claim_id"
      "file_span" ->
        CsFileSpan
          <$> o .: "file_path"
          <*> o .: "content"
          <*> o .:? "start_line"
          <*> o .:? "end_line"
          <*> o .:? "page"
      "figure_file" -> CsFigureFile <$> o .: "file_path" <*> o .: "sha256"
      "formal_proof" ->
        CsFormalProof
          <$> o .: "prover"
          <*> o .: "declaration"
          <*> o .: "file_path"
          <*> o .: "file_sha256"
          <*> o .: "axioms"
          <*> o .: "sorry_count"
          <*> o .: "flags"
      "runtime" -> CsRuntime <$> o .: "kind" <*> o .: "label" <*> o .: "value"
      other -> fail ("Unknown ClaimSource source_type: " <> T.unpack other)

-- | Archived snapshot of a previous revision of a finding or figure claim.
data ClaimRevision = ClaimRevision
  { rvRevision :: !Int
  , rvTitle :: !Text
  , rvContent :: !Text
  , rvPriority :: !RecallPriority
  , rvSources :: ![ClaimSource]
  , rvRecordedAt :: !Text
  }
  deriving (Eq, Show)

instance ToJSON ClaimRevision where
  toJSON r =
    object
      [ "revision" .= rvRevision r
      , "title" .= rvTitle r
      , "content" .= rvContent r
      , "recall_priority" .= rvPriority r
      , "sources" .= rvSources r
      , "recorded_at" .= rvRecordedAt r
      ]

instance FromJSON ClaimRevision where
  parseJSON = withObject "ClaimRevision" $ \o ->
    ClaimRevision
      <$> o .: "revision"
      <*> o .: "title"
      <*> o .: "content"
      <*> o .: "recall_priority"
      <*> o .: "sources"
      <*> o .: "recorded_at"

-- | Full claim record in the workspace Knowledge Graph.
data ClaimRecord = ClaimRecord
  { crId :: !ClaimId
  , crKind :: !KnowledgeType
  , crTitle :: !Text
  , crContent :: !Text
  , crPriority :: !RecallPriority
  , crTaskId :: !(Maybe Text)
  , crSessionId :: !(Maybe Text)
  , crRevision :: !Int
  , crCreatedAt :: !Text
  , crUpdatedAt :: !Text
  , crSources :: ![ClaimSource]
  , crRelated :: ![ClaimId]
  }
  deriving (Eq, Show)

instance ToJSON ClaimRecord where
  toJSON c =
    object
      [ "claim_id" .= crId c
      , "knowledge_type" .= crKind c
      , "title" .= crTitle c
      , "content" .= crContent c
      , "recall_priority" .= crPriority c
      , "task_id" .= crTaskId c
      , "session_id" .= crSessionId c
      , "revision" .= crRevision c
      , "created_at" .= crCreatedAt c
      , "updated_at" .= crUpdatedAt c
      , "sources" .= crSources c
      , "related_ids" .= crRelated c
      , "citation" .= citationPill (crId c) Nothing
      ]

instance FromJSON ClaimRecord where
  parseJSON = withObject "ClaimRecord" $ \o ->
    ClaimRecord
      <$> o .: "claim_id"
      <*> o .: "knowledge_type"
      <*> o .: "title"
      <*> o .: "content"
      <*> o .: "recall_priority"
      <*> o .:? "task_id"
      <*> o .:? "session_id"
      <*> o .: "revision"
      <*> o .: "created_at"
      <*> o .: "updated_at"
      <*> o .: "sources"
      <*> o .: "related_ids"

-- | Dual-mode claim query: either @cqQuery@ (relevance-ranked search) OR
-- exact structural filters with optional DAG @cqDegree@ expansion.
data ClaimQuery = ClaimQuery
  { cqQuery :: !(Maybe Text)
  , cqClaimIds :: !(Maybe [ClaimId])
  , cqKind :: !(Maybe KnowledgeType)
  , cqTaskId :: !(Maybe Text)
  , cqSessionId :: !(Maybe Text)
  , cqContentPattern :: !(Maybe Text)
  , cqMinPriority :: !(Maybe RecallPriority)
  , cqDegree :: !Int
  }
  deriving (Eq, Show)

defaultClaimQuery :: ClaimQuery
defaultClaimQuery =
  ClaimQuery
    { cqQuery = Nothing
    , cqClaimIds = Nothing
    , cqKind = Nothing
    , cqTaskId = Nothing
    , cqSessionId = Nothing
    , cqContentPattern = Nothing
    , cqMinPriority = Nothing
    , cqDegree = 0
    }

data QueryResult = QueryResult
  { qrClaims :: ![ClaimRecord]
  , qrTotalMatched :: !Int
  , qrTruncated :: !Bool
  , qrWarning :: !(Maybe Text)
  }
  deriving (Eq, Show)

instance ToJSON QueryResult where
  toJSON r =
    object
      [ "claims" .= qrClaims r
      , "total_matched" .= qrTotalMatched r
      , "truncated" .= qrTruncated r
      , "warning" .= qrWarning r
      ]

data KnowledgeEdge = KnowledgeEdge
  { keFrom :: !ClaimId
  , keTo :: !ClaimId
  , keKind :: !Text
  -- ^ @"supports"@ (provenance source -> finding) or @"related"@ (non-causal link)
  }
  deriving (Eq, Show)

instance ToJSON KnowledgeEdge where
  toJSON e =
    object
      [ "from" .= keFrom e
      , "to" .= keTo e
      , "kind" .= keKind e
      ]

data KnowledgeGraphSnapshot = KnowledgeGraphSnapshot
  { kgsClaims :: ![ClaimRecord]
  , kgsEdges :: ![KnowledgeEdge]
  , kgsCountByKind :: !(Map Text Int)
  , kgsCountByPriority :: !(Map Text Int)
  }
  deriving (Eq, Show)

instance ToJSON KnowledgeGraphSnapshot where
  toJSON s =
    object
      [ "claims" .= kgsClaims s
      , "edges" .= kgsEdges s
      , "counts_by_kind" .= kgsCountByKind s
      , "counts_by_priority" .= kgsCountByPriority s
      ]

newtype KnowledgeError = KnowledgeError {unKnowledgeError :: Text}
  deriving (Eq, Show)
