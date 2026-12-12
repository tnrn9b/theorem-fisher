-- | Shared structured result tables with sealed 'RuntimeStamp' provenance.
module Fisher.Task.Table
  ( -- * Sealed runtime provenance
    RuntimeStamp
  , stampSource
    -- * Schema and cell types
  , ColType (..)
  , CellVal (..)
  , TableSchema (..)
  , TableRow (..)
  , ResultTable (..)
  , TableError (..)
    -- * Table operations
  , defineTable
  , recordRuntimeRow
  , citeRow
  , renderTablePrompt
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value, (.:), (.=))
import qualified Data.Aeson as A
import qualified Data.Aeson.Types as AT
import qualified Data.ByteString.Lazy as BL
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (Down (..))
import Data.Proxy (Proxy)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Fisher.Role (CanTask, PromptPart, static, tool)
import Fisher.Task.Table.Internal (RuntimeStamp, stampSource)
import Fisher.Task.Types (TaskId (..))

-- | Supported column value types in a 'ResultTable'.
data ColType
  = ColText
  | ColInt
  | ColDouble
  | ColBool
  | ColJson
  deriving (Eq, Ord, Show, Enum, Bounded)

renderColType :: ColType -> Text
renderColType = \case
  ColText -> "text"
  ColInt -> "int"
  ColDouble -> "double"
  ColBool -> "bool"
  ColJson -> "json"

parseColType :: Text -> AT.Parser ColType
parseColType = \case
  "text" -> pure ColText
  "int" -> pure ColInt
  "double" -> pure ColDouble
  "bool" -> pure ColBool
  "json" -> pure ColJson
  other -> fail ("unknown ColType " <> T.unpack other)

instance ToJSON ColType where
  toJSON = A.String . renderColType
  toEncoding = toEncoding . renderColType

instance FromJSON ColType where
  parseJSON = A.withText "ColType" parseColType

-- | Typed cell value stored in a 'TableRow'.
data CellVal
  = VText Text
  | VInt Int
  | VDouble Double
  | VBool Bool
  | VJson Value
  | VNull
  deriving (Eq, Show)

instance ToJSON CellVal where
  toJSON = \case
    VText t -> A.object ["tag" .= ("text" :: Text), "value" .= t]
    VInt i -> A.object ["tag" .= ("int" :: Text), "value" .= i]
    VDouble d -> A.object ["tag" .= ("double" :: Text), "value" .= d]
    VBool b -> A.object ["tag" .= ("bool" :: Text), "value" .= b]
    VJson v -> A.object ["tag" .= ("json" :: Text), "value" .= v]
    VNull -> A.object ["tag" .= ("null" :: Text)]
  toEncoding = \case
    VText t -> A.pairs ("tag" .= ("text" :: Text) <> "value" .= t)
    VInt i -> A.pairs ("tag" .= ("int" :: Text) <> "value" .= i)
    VDouble d -> A.pairs ("tag" .= ("double" :: Text) <> "value" .= d)
    VBool b -> A.pairs ("tag" .= ("bool" :: Text) <> "value" .= b)
    VJson v -> A.pairs ("tag" .= ("json" :: Text) <> "value" .= v)
    VNull -> A.pairs ("tag" .= ("null" :: Text))

instance FromJSON CellVal where
  parseJSON = A.withObject "CellVal" $ \o ->
    (o .: "tag" :: AT.Parser Text) >>= \case
      "text" -> VText <$> o .: "value"
      "int" -> VInt <$> o .: "value"
      "double" -> VDouble <$> o .: "value"
      "bool" -> VBool <$> o .: "value"
      "json" -> VJson <$> o .: "value"
      "null" -> pure VNull
      other -> fail ("unknown CellVal tag " <> T.unpack other)

-- | Upfront schema declaration for a 'ResultTable'.
data TableSchema = TableSchema
  { tsName :: Text
  , tsColumns :: [(Text, ColType)]
  , tsProtocol :: Text
  }
  deriving (Eq, Show)

instance ToJSON TableSchema where
  toJSON s =
    A.object
      [ "name" .= tsName s
      , "columns" .= tsColumns s
      , "protocol" .= tsProtocol s
      ]
  toEncoding s =
    A.pairs
      ( "name" .= tsName s
          <> "columns" .= tsColumns s
          <> "protocol" .= tsProtocol s
      )

instance FromJSON TableSchema where
  parseJSON = A.withObject "TableSchema" $ \o ->
    TableSchema
      <$> o .: "name"
      <*> o .: "columns"
      <*> o .: "protocol"

-- | Single runtime-recorded row keyed by 'TaskId'.
data TableRow = TableRow
  { trRowId :: TaskId
  , trCells :: Map Text CellVal
  , trUpdatedAt :: Double
  , trSource :: Text
  }
  deriving (Eq, Show)

instance ToJSON TableRow where
  toJSON r =
    A.object
      [ "row_id" .= trRowId r
      , "cells" .= trCells r
      , "updated_at" .= trUpdatedAt r
      , "source" .= trSource r
      ]
  toEncoding r =
    A.pairs
      ( "row_id" .= trRowId r
          <> "cells" .= trCells r
          <> "updated_at" .= trUpdatedAt r
          <> "source" .= trSource r
      )

instance FromJSON TableRow where
  parseJSON = A.withObject "TableRow" $ \o ->
    TableRow
      <$> o .: "row_id"
      <*> o .: "cells"
      <*> o .: "updated_at"
      <*> o .: "source"

-- | Structured result table keyed by 'TaskId' to avoid row-ID collisions.
data ResultTable = ResultTable
  { rtSchema :: TableSchema
  , rtRows :: Map TaskId TableRow
  }
  deriving (Eq, Show)

instance ToJSON ResultTable where
  toJSON t =
    A.object
      [ "schema" .= rtSchema t
      , "rows" .= rtRows t
      ]
  toEncoding t =
    A.pairs
      ( "schema" .= rtSchema t
          <> "rows" .= rtRows t
      )

instance FromJSON ResultTable where
  parseJSON = A.withObject "ResultTable" $ \o ->
    ResultTable
      <$> o .: "schema"
      <*> o .: "rows"

-- | Validation errors for schema definition and runtime row recording.
data TableError
  = ErrEmptyTableName
  | ErrDuplicateColumn Text
  | ErrEmptyColumnName
  | ErrUnknownColumn Text
  | ErrTypeMismatch Text ColType CellVal
  | ErrNonFiniteDouble Text Double
  deriving (Eq, Show)

-- | Define an empty 'ResultTable' after validating table and column names.
defineTable :: CanTask r => Proxy r -> TableSchema -> Either TableError ResultTable
defineTable _ schema
  | T.null (T.strip (tsName schema)) = Left ErrEmptyTableName
  | otherwise = do
      validateColumns Set.empty (tsColumns schema)
      Right (ResultTable schema Map.empty)
  where
    validateColumns :: Set Text -> [(Text, ColType)] -> Either TableError ()
    validateColumns _ [] = Right ()
    validateColumns seen ((col, _) : rest)
      | T.null (T.strip col) = Left ErrEmptyColumnName
      | col `Set.member` seen = Left (ErrDuplicateColumn col)
      | otherwise = validateColumns (Set.insert col seen) rest

-- | Record or upsert a runtime-provenance row keyed by 'TaskId'.
-- Rejects unknown columns, type mismatches, and non-finite 'VDouble' values
-- without mutating the table.
recordRuntimeRow ::
  RuntimeStamp ->
  Double ->
  TaskId ->
  Map Text CellVal ->
  ResultTable ->
  Either TableError ResultTable
recordRuntimeRow stamp now tid cells tbl = do
  let colMap = Map.fromList (tsColumns (rtSchema tbl))
  mapM_ (validateCell colMap) (Map.toList cells)
  let mergedCells =
        case Map.lookup tid (rtRows tbl) of
          Nothing -> cells
          Just prev -> Map.union cells (trCells prev)
      row =
        TableRow
          { trRowId = tid
          , trCells = mergedCells
          , trUpdatedAt = now
          , trSource = stampSource stamp
          }
  Right tbl {rtRows = Map.insert tid row (rtRows tbl)}

validateCell :: Map Text ColType -> (Text, CellVal) -> Either TableError ()
validateCell colMap (col, val) =
  case Map.lookup col colMap of
    Nothing -> Left (ErrUnknownColumn col)
    Just expected ->
      case (expected, val) of
        (_, VNull) -> Right ()
        (ColText, VText _) -> Right ()
        (ColInt, VInt _) -> Right ()
        (ColDouble, VDouble d)
          | isNaN d || isInfinite d -> Left (ErrNonFiniteDouble col d)
          | otherwise -> Right ()
        (ColBool, VBool _) -> Right ()
        (ColJson, VJson _) -> Right ()
        (expTy, v) -> Left (ErrTypeMismatch col expTy v)

-- | Format a compact citation handle referencing a table row.
citeRow :: Text -> TaskId -> Text
citeRow name tid = "table:" <> name <> "#" <> unTaskId tid

-- | Render a compact markdown table wrapped in provenance-tagged 'PromptPart's,
-- keeping the header intact and prioritizing errored and newest rows within @maxChars@.
renderTablePrompt :: Int -> ResultTable -> PromptPart
renderTablePrompt maxChars tbl
  | null allRows = static headerText
  | fullLen <= maxChars = static headerText <> mconcat (map snd rowPairs)
  | otherwise = selectWithBudget
  where
    schema = rtSchema tbl
    colNames = map fst (tsColumns schema)
    headerText =
      T.intercalate
        "\n"
        [ "# Table: " <> tsName schema
        , "| " <> T.intercalate " | " ("row_id" : colNames) <> " |"
        , "| " <> T.intercalate " | " (replicate (1 + length colNames) "---") <> " |"
        ]
    allRows = Map.elems (rtRows tbl)
    orderedRows = sortOn (\r -> (not (isErroredRow r), Down (trUpdatedAt r), Down (trRowId r))) allRows
    rowPairs = map (\r -> (rowLength r, renderRowPart r)) orderedRows
    fullLen = T.length headerText + sum (map fst rowPairs)
    totalCount = length orderedRows

    rowLength :: TableRow -> Int
    rowLength r =
      3 + T.length (sanitizeCell (unTaskId (trRowId r))) + sum [3 + T.length (renderCell col r) | col <- colNames] + 2

    renderRowPart :: TableRow -> PromptPart
    renderRowPart r =
      static "\n| "
        <> tool (sanitizeCell (unTaskId (trRowId r)))
        <> mconcat [static " | " <> tool (renderCell col r) | col <- colNames]
        <> static " |"

    selectWithBudget :: PromptPart
    selectWithBudget =
      let headerLen = T.length headerText
          bestK = go 0 headerLen rowPairs
       in if bestK > 0
            then
              let omitted = totalCount - bestK
                  keptParts = map snd (take bestK rowPairs)
               in static headerText <> mconcat keptParts <> static (omittedLine omitted)
            else
              let zeroFooter = omittedLine totalCount
               in if headerLen + T.length zeroFooter <= maxChars
                    then static headerText <> static zeroFooter
                    else static headerText

    go :: Int -> Int -> [(Int, PromptPart)] -> Int
    go k _ [] = k
    go k accLen ((rLen, _) : rest)
      | nextK < totalCount && nextLen + footerLen <= maxChars = go nextK nextLen rest
      | otherwise = k
      where
        nextK = k + 1
        nextLen = accLen + rLen
        footerLen = T.length (omittedLine (totalCount - nextK))

    omittedLine :: Int -> Text
    omittedLine n = "\n... (" <> T.pack (show n) <> " rows omitted)"

isErroredRow :: TableRow -> Bool
isErroredRow row = any isErr (Map.elems (trCells row))
  where
    isErr (VText t) =
      let low = T.toLower (T.strip t)
       in "error:" `T.isPrefixOf` low || low == "failed" || "failed:" `T.isPrefixOf` low
    isErr _ = False

sanitizeCell :: Text -> Text
sanitizeCell = T.replace "|" "\\|" . T.replace "\n" " " . T.replace "\r" " "

renderCell :: Text -> TableRow -> Text
renderCell col row =
  case Map.lookup col (trCells row) of
    Nothing -> ""
    Just val -> renderVal val

renderVal :: CellVal -> Text
renderVal = \case
  VText t -> sanitizeCell t
  VInt i -> T.pack (show i)
  VDouble d -> T.pack (show d)
  VBool True -> "true"
  VBool False -> "false"
  VJson v -> sanitizeCell (TE.decodeUtf8 (BL.toStrict (A.encode v)))
  VNull -> ""
