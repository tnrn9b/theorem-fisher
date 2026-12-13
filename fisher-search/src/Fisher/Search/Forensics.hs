{-# LANGUAGE MultiWayIf #-}

-- | Static proof-forensics graph builder and query engine.
--
-- Builds a prover-agnostic dependency and integrity graph ('ForensicsGraph')
-- from theorem-prover source files without requiring a live prover toolchain.
-- Currently ships with a Lean 4 analyzer built on "Fisher.Search.Index".
--
-- Key forensic capabilities:
--
--   * Separates 'EdgeStatement' (references in a declaration's type / claim)
--     from 'EdgeBody' (references in a definition's RHS or proof body), so
--     definitional sleights of hand (e.g. @def P := OtherClass@) stand out.
--   * Flags per-declaration integrity signals (@sorry@, @axiom@,
--     @native_decide@, @unsafe@/@partial@/@implemented_by@/@extern@,
--     @Classical.*@, and thin alias definitions) plus file-level anomalies
--     (@#exit@, @set_option maxHeartbeats 0@, @#print axioms@).
--   * Supports focused subgraph slicing (backward/forward/both cones),
--     shortest-path discovery between two declarations, transitive trust-cone
--     auditing, namespace-level macro overviews, and DOT/Mermaid/JSON export.
module Fisher.Search.Forensics
  ( -- * Graph IR (prover-agnostic)
    ProverKind (..)
  , proverText
  , EdgeKind (..)
  , edgeKindText
  , NodeFlag (..)
  , flagText
  , FlagSeverity (..)
  , flagSeverity
  , FileFlagKind (..)
  , fileFlagKindText
  , FileFlag (..)
  , ForensicsNode (..)
  , ForensicsEdge (..)
  , ForensicsGraph (..)
    -- * Analysis entry points
  , analyzePath
  , analyzeFiles
    -- * Queries & analytics
  , SliceDirection (..)
  , EdgeFilter (..)
  , SliceQuery (..)
  , defaultSliceQuery
  , SubgraphResult (..)
  , PathStep (..)
  , PathResult (..)
  , TrustCone (..)
  , NamespaceNode (..)
  , NamespaceEdge (..)
  , NamespaceOverview (..)
  , NodeDetail (..)
  , GraphSummary (..)
  , resolveNodeId
  , summarizeGraph
  , sliceSubgraph
  , findShortestPath
  , computeTrustCone
  , namespaceOverview
  , searchNodes
  , nodeDetail
    -- * Exporters & human-readable renderers
  , subgraphToDot
  , subgraphToMermaid
  , renderTextSummary
  , renderTrustReport
  , renderPathReport
  ) where

import Control.Exception (IOException, try)
import Control.Monad (forM)
import Data.Aeson (ToJSON (..), object, (.=))
import Data.Char (isAlphaNum, isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.List (foldl', isPrefixOf, sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import qualified Data.Sequence as Seq
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Vector as V
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , listDirectory
  , pathIsSymbolicLink
  )
import System.FilePath
  ( dropExtension
  , takeExtension
  , takeFileName
  , (</>)
  )

import Fisher.Search.Index
  ( Entry (..)
  , Index (..)
  , Kind (..)
  , entryKey
  , kindText
  , maskSource
  , moduleOf
  , scanTextWith
  , statementEnd
  )

-- Types ----------------------------------------------------------------

data ProverKind = ProverLean4
  deriving (Eq, Ord, Show, Enum, Bounded)

proverText :: ProverKind -> Text
proverText ProverLean4 = "lean4"

instance ToJSON ProverKind where
  toJSON = toJSON . proverText

data EdgeKind = EdgeStatement | EdgeBody
  deriving (Eq, Ord, Show, Enum, Bounded)

edgeKindText :: EdgeKind -> Text
edgeKindText = \case
  EdgeStatement -> "statement"
  EdgeBody -> "body"

instance ToJSON EdgeKind where
  toJSON = toJSON . edgeKindText

data NodeFlag
  = FlagSorry
  | FlagAxiom
  | FlagNativeDecide
  | FlagUnsafe
  | FlagClassical
  | FlagAliasDef
  deriving (Eq, Ord, Show, Enum, Bounded)

flagText :: NodeFlag -> Text
flagText = \case
  FlagSorry -> "sorry"
  FlagAxiom -> "axiom"
  FlagNativeDecide -> "native_decide"
  FlagUnsafe -> "unsafe"
  FlagClassical -> "classical"
  FlagAliasDef -> "alias_def"

instance ToJSON NodeFlag where
  toJSON = toJSON . flagText

data FlagSeverity = SeverityCritical | SeverityWarning | SeverityInfo
  deriving (Eq, Ord, Show, Enum, Bounded)

flagSeverity :: NodeFlag -> FlagSeverity
flagSeverity = \case
  FlagSorry -> SeverityCritical
  FlagAxiom -> SeverityCritical
  FlagNativeDecide -> SeverityCritical
  FlagUnsafe -> SeverityCritical
  FlagAliasDef -> SeverityWarning
  FlagClassical -> SeverityInfo

data FileFlagKind
  = FileExit
  | FileMaxHeartbeatsZero
  | FilePrintAxioms
  | FileUnsafeAttr
  | FileSkipped
  deriving (Eq, Ord, Show, Enum, Bounded)

fileFlagKindText :: FileFlagKind -> Text
fileFlagKindText = \case
  FileExit -> "exit"
  FileMaxHeartbeatsZero -> "max_heartbeats_zero"
  FilePrintAxioms -> "print_axioms"
  FileUnsafeAttr -> "unsafe_attr"
  FileSkipped -> "skipped"

instance ToJSON FileFlagKind where
  toJSON = toJSON . fileFlagKindText

data FileFlag = FileFlag
  { ffFile :: !FilePath
  , ffLine :: !Int
  , ffKind :: !FileFlagKind
  , ffText :: !Text
  }
  deriving (Eq, Show)

instance ToJSON FileFlag where
  toJSON f =
    object
      [ "file" .= ffFile f
      , "line" .= ffLine f
      , "kind" .= ffKind f
      , "text" .= ffText f
      ]

data ForensicsNode = ForensicsNode
  { fnId :: !Text
  , fnName :: !Text
  , fnShortName :: !Text
  , fnNamespace :: !Text
  , fnKind :: !Kind
  , fnFile :: !FilePath
  , fnModule :: !Text
  , fnStartLine :: !Int
  , fnEndLine :: !Int
  , fnPrivate :: !Bool
  , fnStatement :: !Text
  , fnBodyPreview :: !Text
  , fnStatementUses :: ![Text]
  , fnBodyUses :: ![Text]
  , fnUsedBy :: ![Text]
  , fnFlags :: ![NodeFlag]
  , fnAliasTargets :: ![Text]
  }
  deriving (Eq, Show)

instance ToJSON ForensicsNode where
  toJSON n =
    object
      [ "id" .= fnId n
      , "name" .= fnName n
      , "shortName" .= fnShortName n
      , "namespace" .= fnNamespace n
      , "kind" .= kindText (fnKind n)
      , "file" .= fnFile n
      , "module" .= fnModule n
      , "startLine" .= fnStartLine n
      , "endLine" .= fnEndLine n
      , "private" .= fnPrivate n
      , "statement" .= fnStatement n
      , "bodyPreview" .= fnBodyPreview n
      , "statementUses" .= fnStatementUses n
      , "bodyUses" .= fnBodyUses n
      , "usedBy" .= fnUsedBy n
      , "inDegree" .= length (fnUsedBy n)
      , "outDegree" .= length (nubOrd (fnStatementUses n <> fnBodyUses n))
      , "flags" .= fnFlags n
      , "aliasTargets" .= fnAliasTargets n
      ]

data ForensicsEdge = ForensicsEdge
  { feFrom :: !Text
  , feTo :: !Text
  , feKind :: !EdgeKind
  }
  deriving (Eq, Ord, Show)

instance ToJSON ForensicsEdge where
  toJSON e =
    object
      [ "from" .= feFrom e
      , "to" .= feTo e
      , "kind" .= feKind e
      ]

data ForensicsGraph = ForensicsGraph
  { fgProver :: !ProverKind
  , fgRoot :: !FilePath
  , fgIsSingleFile :: !Bool
  , fgFiles :: ![FilePath]
  , fgNodes :: !(Map Text ForensicsNode)
  , fgOrder :: ![Text]
  , fgEdges :: ![ForensicsEdge]
  , fgFileFlags :: ![FileFlag]
  , fgSourceLines :: !(Map FilePath (V.Vector Text))
  }
  deriving (Eq, Show)

-- Analysis -------------------------------------------------------------

-- | Analyze either a single @.lean@ file or a directory (Lake project or
-- folder of @.lean@ files) without requiring a Lean toolchain.
analyzePath :: FilePath -> IO (Either Text ForensicsGraph)
analyzePath rawPath = do
  isFile <- doesFileExist rawPath
  isDir <- doesDirectoryExist rawPath
  if
    | isFile -> do
        canon <- canonicalizePath rawPath
        r <- try (TIO.readFile canon) :: IO (Either IOException Text)
        case r of
          Left e -> pure (Left ("could not read file: " <> T.pack (show e)))
          Right txt ->
            let rel = takeFileName canon
                modName = T.pack (dropExtension rel)
             in pure (analyzeFiles canon True [(rel, modName, txt)])
    | isDir -> do
        canon <- canonicalizePath rawPath
        srcDir <- discoverSrcDir canon
        rels <- walkLeanFiles canon srcDir
        if null rels
          then pure (Left ("no .lean files found under " <> T.pack canon))
          else do
            loaded <- forM rels $ \rel -> do
              r <- try (TIO.readFile (canon </> rel)) :: IO (Either IOException Text)
              pure (rel, r)
            let srcRoot = if null srcDir then canon else canon </> srcDir
                good =
                  [ (rel, moduleOf srcRoot (canon </> rel), txt)
                  | (rel, Right txt) <- loaded
                  ]
                skipped =
                  [ FileFlag rel 0 FileSkipped ("could not read: " <> T.pack (show e))
                  | (rel, Left e) <- loaded
                  ]
            pure $ case analyzeFiles canon False good of
              Left err -> Left err
              Right g -> Right g {fgFileFlags = skipped <> fgFileFlags g}
    | otherwise ->
        pure (Left ("path does not exist: " <> T.pack rawPath))

-- | Pure forensic analyzer over @(relPath, moduleName, sourceText)@ tuples.
analyzeFiles :: FilePath -> Bool -> [(FilePath, Text, Text)] -> Either Text ForensicsGraph
analyzeFiles root isSingle inputs =
  let -- Pass 1: mask each file and collect declarations via Fisher.Search.Index
      prepped = map prepFile inputs
      skippedFlags = [FileFlag rel 0 FileSkipped why | (rel, _, _, Left why) <- prepped]
      validFiles = [(rel, m, orig, mls) | (rel, m, orig, Right mls) <- prepped]
   in if null validFiles
        then case skippedFlags of
          (f : _) -> Left (ffText f)
          [] -> Left "no Lean source files to analyze"
        else
          let -- First build a combined Index across all valid files so cross-file
              -- references resolve cleanly via scanTextWith.
              baseEntries =
                concatMap
                  ( \(rel, m, orig, _) ->
                      case scanTextWith emptyIndex rel m orig of
                        Right pairs -> map fst pairs
                        Left _ -> []
                  )
                  validFiles
              combinedIndex =
                Index
                  { ixEntries = baseEntries
                  , ixImports = M.empty
                  , ixByName = M.fromListWith (\_ o -> o) (zip (map entryKey baseEntries) [0 ..])
                  }
              -- Pass 2: resolve statements + bodies against the combined Index
              perFile = map (analyzeOneFile combinedIndex) validFiles
              allNodesRaw = concatMap (\(_, ns, _) -> ns) perFile
              allFileFlags = skippedFlags <> concatMap (\(_, _, fs) -> fs) perFile
              srcMap = M.fromList [(rel, V.fromList (T.splitOn "\n" (normalizeText orig))) | (rel, _, orig, _) <- validFiles]
              -- Deduplicate node IDs keeping first occurrence (matches Index.hs)
              (nodeMap0, orderRev) =
                foldl'
                  ( \(mp, ord) n ->
                      if M.member (fnId n) mp
                        then (mp, ord)
                        else (M.insert (fnId n) n mp, fnId n : ord)
                  )
                  (M.empty, [])
                  allNodesRaw
              order = reverse orderRev
              validIds = M.keysSet nodeMap0
              -- Filter uses to nodes present in the graph and build edges + reverse index
              nodeMap1 =
                M.map
                  ( \n ->
                      let stUses = filter (`S.member` validIds) (fnStatementUses n)
                          bdUses = filter (`S.member` validIds) (fnBodyUses n)
                          aliases = filter (`S.member` validIds) (fnAliasTargets n)
                       in n {fnStatementUses = stUses, fnBodyUses = bdUses, fnAliasTargets = aliases}
                  )
                  nodeMap0
              edges =
                concatMap
                  ( \nid ->
                      case M.lookup nid nodeMap1 of
                        Nothing -> []
                        Just n ->
                          [ForensicsEdge nid t EdgeStatement | t <- fnStatementUses n]
                            <> [ForensicsEdge nid t EdgeBody | t <- fnBodyUses n]
                  )
                  order
              revAdj =
                foldl'
                  ( \mp e ->
                      M.insertWith (<>) (feTo e) [feFrom e] mp
                  )
                  M.empty
                  edges
              nodeMap2 =
                M.mapWithKey
                  (\nid n -> n {fnUsedBy = nubOrd (reverse (M.findWithDefault [] nid revAdj))})
                  nodeMap1
           in Right
                ForensicsGraph
                  { fgProver = ProverLean4
                  , fgRoot = root
                  , fgIsSingleFile = isSingle
                  , fgFiles = map (\(rel, _, _, _) -> rel) validFiles
                  , fgNodes = nodeMap2
                  , fgOrder = order
                  , fgEdges = edges
                  , fgFileFlags = allFileFlags
                  , fgSourceLines = srcMap
                  }
  where
    emptyIndex = Index [] M.empty M.empty

prepFile :: (FilePath, Text, Text) -> (FilePath, Text, Text, Either Text (V.Vector Text))
prepFile (rel, m, orig) =
  let norm = normalizeText orig
   in case maskSource (T.unpack norm) of
        Left why -> (rel, m, norm, Left why)
        Right masked -> (rel, m, norm, Right (V.fromList (T.splitOn "\n" (T.pack masked))))

normalizeText :: Text -> Text
normalizeText t0 = T.replace "\r\n" "\n" (T.dropWhile (== '\xFEFF') t0)

analyzeOneFile :: Index -> (FilePath, Text, Text, V.Vector Text) -> (FilePath, [ForensicsNode], [FileFlag])
analyzeOneFile combinedIx (rel, modName, orig, maskedLines) =
  let origLines = V.fromList (T.splitOn "\n" orig)
      totalLines = V.length origLines
      fileFlags = scanFileFlags rel origLines maskedLines
   in case scanTextWith combinedIx rel modName orig of
        Left why -> (rel, [], FileFlag rel 0 FileSkipped why : fileFlags)
        Right pairs ->
          let sorted = sortOn (eLine . fst) pairs
              nextStarts = map (eLine . fst) (drop 1 sorted) <> [totalLines + 1]
              nodes =
                [ buildNode rel modName origLines maskedLines entry resolver nextStart
                | ((entry, resolver), nextStart) <- zip sorted nextStarts
                ]
           in (rel, nodes, fileFlags)

buildNode
  :: FilePath
  -> Text
  -> V.Vector Text
  -> V.Vector Text
  -> Entry
  -> (Text -> [Text])
  -> Int
  -> ForensicsNode
buildNode rel modName origLines maskedLines entry resolver nextStart =
  let startIdx = max 0 (eLine entry - 1)
      rawEndIdx = min (V.length origLines - 1) (max startIdx (nextStart - 2))
      endIdx = trimDeclEnd startIdx rawEndIdx maskedLines
      sliceVec v = [v V.! i | i <- [startIdx .. endIdx], i < V.length v]
      declOrigLines = sliceVec origLines
      declMaskedLines = sliceVec maskedLines
      kwCol = case declMaskedLines of
        (l : _) -> T.length (T.takeWhile isSpace l)
        [] -> 0
      (stmtRelEnd, cutCol) = statementEnd kwCol declMaskedLines
      (stmtMasked, bodyMasked) = splitAtCut stmtRelEnd cutCol declMaskedLines
      (_, bodyOrig) = splitAtCut stmtRelEnd cutCol declOrigLines
      -- Attribute line immediately preceding declaration (e.g. @[implemented_by ...])
      prevAttrLine =
        if startIdx > 0 && startIdx - 1 < V.length maskedLines
          then
            let p = T.strip (maskedLines V.! (startIdx - 1))
             in if "@[" `T.isPrefixOf` p then p else ""
          else ""
      bodyUses = resolver bodyMasked
      (flags, aliasTargets) =
        detectNodeFlags (eKind entry) prevAttrLine stmtMasked bodyMasked bodyUses (endIdx - startIdx + 1)
      (ns, shortNm) = splitName modName (eName entry)
      bodyPreview = T.take 1200 (T.strip bodyOrig)
   in ForensicsNode
        { fnId = entryKey entry
        , fnName = eName entry
        , fnShortName = shortNm
        , fnNamespace = ns
        , fnKind = eKind entry
        , fnFile = rel
        , fnModule = modName
        , fnStartLine = startIdx + 1
        , fnEndLine = endIdx + 1
        , fnPrivate = ePrivate entry
        , fnStatement = eStatement entry
        , fnBodyPreview = bodyPreview
        , fnStatementUses = eUses entry
        , fnBodyUses = bodyUses
        , fnUsedBy = []
        , fnFlags = flags
        , fnAliasTargets = aliasTargets
        }

-- | Find the real last line of a declaration before the next declaration:
-- stops before column-0 structural commands (@end@, @namespace@, @section@,
-- @open@, @variable@, @#print@, @#exit@, @#eval@, etc.) and trims trailing
-- blank/comment lines.
trimDeclEnd :: Int -> Int -> V.Vector Text -> Int
trimDeclEnd startIdx rawEndIdx maskedLines =
  let stopAt = findBoundary (startIdx + 1)
      trimmed = trimBack stopAt
   in max startIdx trimmed
  where
    findBoundary i
      | i > rawEndIdx = rawEndIdx
      | i >= V.length maskedLines = rawEndIdx
      | isBoundaryLine (maskedLines V.! i) = i - 1
      | otherwise = findBoundary (i + 1)
    trimBack i
      | i <= startIdx = startIdx
      | i >= V.length maskedLines = trimBack (i - 1)
      | T.null (T.strip (maskedLines V.! i)) = trimBack (i - 1)
      | otherwise = i

isBoundaryLine :: Text -> Bool
isBoundaryLine l
  | T.null l || isSpace (T.head l) = False
  | otherwise = case T.words l of
      (w : _) ->
        w
          `elem` [ "namespace"
                 , "end"
                 , "section"
                 , "mutual"
                 , "open"
                 , "variable"
                 , "variables"
                 , "universe"
                 , "universes"
                 , "import"
                 , "set_option"
                 , "attribute"
                 , "notation"
                 , "infix"
                 , "infixl"
                 , "infixr"
                 , "prefix"
                 , "postfix"
                 , "macro"
                 , "syntax"
                 , "elab"
                 , "#exit"
                 , "#print"
                 , "#eval"
                 , "#check"
                 , "#reduce"
                 ]
      [] -> False

splitAtCut :: Int -> Int -> [Text] -> (Text, Text)
splitAtCut k cut ls =
  let (before, rest) = splitAt k ls
   in case rest of
        [] -> (T.intercalate "\n" before, "")
        (mid : after) ->
          let (mHead, mTail) = T.splitAt cut mid
              stmt = T.intercalate "\n" (before <> [mHead])
              body = T.intercalate "\n" (mTail : after)
           in (stmt, body)

splitName :: Text -> Text -> (Text, Text)
splitName modName full =
  case T.breakOnEnd "." full of
    ("", short) -> (modName, short)
    (pref, short) -> (T.dropEnd 1 pref, short)

detectNodeFlags :: Kind -> Text -> Text -> Text -> [Text] -> Int -> ([NodeFlag], [Text])
detectNodeFlags kind prevAttr stmtMasked bodyMasked bodyUses lineSpan =
  let bodyTokens = wordTokens bodyMasked
      stmtTokens = wordTokens (prevAttr <> " " <> stmtMasked)
      hasTok t xs = t `elem` xs
      isSorry = hasTok "sorry" bodyTokens || hasTok "admit" bodyTokens
      isAxiom = kind == KAxiom
      isNative = hasTok "native_decide" bodyTokens
      isUnsafe =
        any (`elem` stmtTokens) ["unsafe", "partial", "implemented_by", "extern"]
          || any (`elem` bodyTokens) ["unsafe"]
      isClassical =
        any
          (`T.isInfixOf` (stmtMasked <> "\n" <> bodyMasked))
          [ "Classical.choice"
          , "Classical.choose"
          , "Classical.em"
          , "Classical.propDecidable"
          , "Classical.byContradiction"
          , "Classical.dec"
          ]
      -- Thin alias / wrapper def: a short def or abbrev (no tactic block, no
      -- control flow) whose body directly points to 1-3 project declarations.
      controlWords = ["by", "match", "if", "fun", "let", "do", "where", "with", "λ", "=>"] :: [Text]
      isAliasDef =
        kind `elem` [KDef, KAbbrev]
          && lineSpan <= 3
          && not (null bodyUses)
          && length bodyUses <= 3
          && not (null bodyTokens)
          && length bodyTokens <= 8
          && not (any (`elem` bodyTokens) controlWords)
      flags =
        [FlagAxiom | isAxiom]
          <> [FlagSorry | isSorry]
          <> [FlagNativeDecide | isNative]
          <> [FlagUnsafe | isUnsafe]
          <> [FlagAliasDef | isAliasDef]
          <> [FlagClassical | isClassical]
   in (flags, if isAliasDef then bodyUses else [])

wordTokens :: Text -> [Text]
wordTokens = filter (not . T.null) . T.split (\c -> not (isAlphaNum c || c == '_' || c == '\'' || c == '.'))

scanFileFlags :: FilePath -> V.Vector Text -> V.Vector Text -> [FileFlag]
scanFileFlags rel origLines maskedLines =
  concatMap checkLine [0 .. V.length maskedLines - 1]
  where
    checkLine i =
      let ml = maskedLines V.! i
          ol = if i < V.length origLines then T.strip (origLines V.! i) else ""
          ln = i + 1
          ws = T.words ml
       in [FileFlag rel ln FileExit (T.take 120 ol) | startsCol0 ml && take 1 ws == ["#exit"]]
            <> [ FileFlag rel ln FileMaxHeartbeatsZero (T.take 120 ol)
               | "set_option" `elem` ws && "maxHeartbeats" `elem` ws && "0" `elem` ws
               ]
            <> [ FileFlag rel ln FilePrintAxioms (T.take 120 ol)
               | startsCol0 ml && take 2 ws == ["#print", "axioms"]
               ]
            <> [ FileFlag rel ln FileUnsafeAttr (T.take 120 ol)
               | ("implemented_by" `T.isInfixOf` ml || "extern" `T.isInfixOf` ml) && "@[" `T.isInfixOf` ml
               ]
    startsCol0 l = not (T.null l) && not (isSpace (T.head l))

-- Directory discovery --------------------------------------------------

discoverSrcDir :: FilePath -> IO FilePath
discoverSrcDir root = do
  toml <- doesFileExist (root </> "lakefile.toml")
  lean <- doesFileExist (root </> "lakefile.lean")
  let path
        | toml = Just (root </> "lakefile.toml")
        | lean = Just (root </> "lakefile.lean")
        | otherwise = Nothing
  case path of
    Nothing -> pure ""
    Just p -> do
      r <- try (TIO.readFile p) :: IO (Either IOException Text)
      pure $ case r of
        Left _ -> ""
        Right txt -> fromMaybe "" (parseSrcDir txt)
  where
    parseSrcDir txt =
      case [T.strip (T.drop 1 rest) | l <- T.lines txt, let s = T.strip l, "srcDir" `T.isPrefixOf` s, let (_, rest) = T.breakOn "=" s, not (T.null rest)] of
        (v : _) ->
          let cleaned = T.dropWhile (\c -> c == '"' || c == ' ') (T.dropWhileEnd (\c -> c == '"' || c == ' ' || c == ',') v)
           in if T.null cleaned then Nothing else Just (T.unpack cleaned)
        [] -> Nothing

walkLeanFiles :: FilePath -> FilePath -> IO [FilePath]
walkLeanFiles root src = sort <$> go (if null src then "" else src)
  where
    lakefiles = ["lakefile.lean", "lakefile.toml"]
    go rel = do
      xs <- either (const []) id <$> (try (listDirectory (root </> rel)) :: IO (Either IOException [FilePath]))
      concat <$> forM (sort xs) (\x -> do
        let r = if null rel then x else rel </> x
            p = root </> r
        isLink <- either (const False) id <$> (try (pathIsSymbolicLink p) :: IO (Either IOException Bool))
        isDir <- doesDirectoryExist p
        if isDir
          then if isLink || "." `isPrefixOf` x || x == "lake-packages" || x == "node_modules" then pure [] else go r
          else pure [r | takeExtension x == ".lean", not ("." `isPrefixOf` x), x `notElem` lakefiles])

-- Queries & Analytics --------------------------------------------------

data SliceDirection = DirBackward | DirForward | DirBoth
  deriving (Eq, Ord, Show, Enum, Bounded)

data EdgeFilter = EdgesAll | EdgesStatement | EdgesBody
  deriving (Eq, Ord, Show, Enum, Bounded)

data SliceQuery = SliceQuery
  { sqFocus :: ![Text]
  , sqDir :: !SliceDirection
  , sqDepth :: !Int
  , sqEdgeFilter :: !EdgeFilter
  , sqKinds :: ![Kind]
  , sqLimit :: !Int
  }
  deriving (Eq, Show)

defaultSliceQuery :: [Text] -> SliceQuery
defaultSliceQuery focus =
  SliceQuery
    { sqFocus = focus
    , sqDir = DirBackward
    , sqDepth = 2
    , sqEdgeFilter = EdgesAll
    , sqKinds = []
    , sqLimit = 80
    }

data SubgraphResult = SubgraphResult
  { srFocus :: ![Text]
  , srNodes :: ![ForensicsNode]
  , srEdges :: ![ForensicsEdge]
  , srTruncated :: !Bool
  , srTotalReachable :: !Int
  }
  deriving (Eq, Show)

instance ToJSON SubgraphResult where
  toJSON r =
    object
      [ "focus" .= srFocus r
      , "nodes" .= srNodes r
      , "edges" .= srEdges r
      , "truncated" .= srTruncated r
      , "totalReachable" .= srTotalReachable r
      ]

data PathStep = PathStep
  { psFrom :: !Text
  , psTo :: !Text
  , psEdgeKind :: !EdgeKind
  , psReverse :: !Bool
  }
  deriving (Eq, Show)

instance ToJSON PathStep where
  toJSON s =
    object
      [ "from" .= psFrom s
      , "to" .= psTo s
      , "kind" .= psEdgeKind s
      , "reverse" .= psReverse s
      ]

data PathResult = PathResult
  { prFrom :: !Text
  , prTo :: !Text
  , prFound :: !Bool
  , prDirected :: !Bool
  , prSteps :: ![PathStep]
  , prNodes :: ![ForensicsNode]
  }
  deriving (Eq, Show)

instance ToJSON PathResult where
  toJSON r =
    object
      [ "from" .= prFrom r
      , "to" .= prTo r
      , "found" .= prFound r
      , "directed" .= prDirected r
      , "steps" .= prSteps r
      , "nodes" .= prNodes r
      ]

data TrustCone = TrustCone
  { tcTarget :: !Text
  , tcReachableCount :: !Int
  , tcAxioms :: ![Text]
  , tcSorries :: ![Text]
  , tcUnsafes :: ![Text]
  , tcNativeDecides :: ![Text]
  , tcClassicals :: ![Text]
  , tcAliasDefs :: ![(Text, [Text])]
  }
  deriving (Eq, Show)

instance ToJSON TrustCone where
  toJSON t =
    object
      [ "target" .= tcTarget t
      , "reachableCount" .= tcReachableCount t
      , "axioms" .= tcAxioms t
      , "sorries" .= tcSorries t
      , "unsafes" .= tcUnsafes t
      , "nativeDecides" .= tcNativeDecides t
      , "classicals" .= tcClassicals t
      , "aliasDefs" .= [object ["id" .= k, "targets" .= ts] | (k, ts) <- tcAliasDefs t]
      ]

data NamespaceNode = NamespaceNode
  { nnName :: !Text
  , nnDeclCount :: !Int
  , nnTheoremCount :: !Int
  , nnDefCount :: !Int
  , nnFlaggedCount :: !Int
  , nnFlags :: !(Map Text Int)
  , nnTopDecls :: ![Text]
  }
  deriving (Eq, Show)

instance ToJSON NamespaceNode where
  toJSON n =
    object
      [ "name" .= nnName n
      , "declCount" .= nnDeclCount n
      , "theoremCount" .= nnTheoremCount n
      , "defCount" .= nnDefCount n
      , "flaggedCount" .= nnFlaggedCount n
      , "flags" .= nnFlags n
      , "topDecls" .= nnTopDecls n
      ]

data NamespaceEdge = NamespaceEdge
  { neFrom :: !Text
  , neTo :: !Text
  , neStatementCount :: !Int
  , neBodyCount :: !Int
  }
  deriving (Eq, Show)

instance ToJSON NamespaceEdge where
  toJSON e =
    object
      [ "from" .= neFrom e
      , "to" .= neTo e
      , "statementCount" .= neStatementCount e
      , "bodyCount" .= neBodyCount e
      ]

data NamespaceOverview = NamespaceOverview
  { noNodes :: ![NamespaceNode]
  , noEdges :: ![NamespaceEdge]
  }
  deriving (Eq, Show)

instance ToJSON NamespaceOverview where
  toJSON o =
    object
      [ "nodes" .= noNodes o
      , "edges" .= noEdges o
      ]

data NodeDetail = NodeDetail
  { ndNode :: !ForensicsNode
  , ndSource :: ![(Int, Text)]
  , ndStatementTargets :: ![ForensicsNode]
  , ndBodyTargets :: ![ForensicsNode]
  , ndCallers :: ![ForensicsNode]
  , ndTrust :: !TrustCone
  }
  deriving (Eq, Show)

instance ToJSON NodeDetail where
  toJSON d =
    object
      [ "node" .= ndNode d
      , "source" .= [object ["line" .= ln, "text" .= txt] | (ln, txt) <- ndSource d]
      , "statementTargets" .= ndStatementTargets d
      , "bodyTargets" .= ndBodyTargets d
      , "callers" .= ndCallers d
      , "trust" .= ndTrust d
      ]

data GraphSummary = GraphSummary
  { gsProver :: !ProverKind
  , gsRoot :: !FilePath
  , gsIsSingleFile :: !Bool
  , gsFileCount :: !Int
  , gsNodeCount :: !Int
  , gsEdgeCount :: !Int
  , gsStatementEdgeCount :: !Int
  , gsBodyEdgeCount :: !Int
  , gsKindCounts :: !(Map Text Int)
  , gsFlagCounts :: !(Map Text Int)
  , gsFileFlags :: ![FileFlag]
  , gsHeadlines :: ![ForensicsNode]
  , gsFlaggedNodes :: ![ForensicsNode]
  }
  deriving (Eq, Show)

instance ToJSON GraphSummary where
  toJSON s =
    object
      [ "prover" .= gsProver s
      , "root" .= gsRoot s
      , "isSingleFile" .= gsIsSingleFile s
      , "fileCount" .= gsFileCount s
      , "nodeCount" .= gsNodeCount s
      , "edgeCount" .= gsEdgeCount s
      , "statementEdgeCount" .= gsStatementEdgeCount s
      , "bodyEdgeCount" .= gsBodyEdgeCount s
      , "kindCounts" .= gsKindCounts s
      , "flagCounts" .= gsFlagCounts s
      , "fileFlags" .= gsFileFlags s
      , "headlines" .= gsHeadlines s
      , "flaggedNodes" .= gsFlaggedNodes s
      ]

-- | Resolve a user-supplied declaration query (exact ID, exact qualified name,
-- or suffix like @main_theorem@ or @Core.Target@) to a canonical 'fnId'.
resolveNodeId :: ForensicsGraph -> Text -> Maybe Text
resolveNodeId g raw
  | M.member q (fgNodes g) = Just q
  | otherwise =
      case [fnId n | n <- M.elems (fgNodes g), fnName n == q] of
        (x : _) -> Just x
        [] ->
          let suffix = "." <> q
              matches =
                [ fnId n
                | nid <- fgOrder g
                , Just n <- [M.lookup nid (fgNodes g)]
                , suffix `T.isSuffixOf` fnName n || fnShortName n == q
                ]
           in case matches of
                (x : _) -> Just x
                [] -> Nothing
  where
    q = T.strip raw

summarizeGraph :: ForensicsGraph -> GraphSummary
summarizeGraph g =
  let nodes = mapMaybe (`M.lookup` fgNodes g) (fgOrder g)
      kindCounts = foldl' (\mp n -> M.insertWith (+) (kindText (fnKind n)) 1 mp) M.empty nodes
      flagCounts =
        foldl'
          (\mp n -> foldl' (\m f -> M.insertWith (+) (flagText f) 1 m) mp (fnFlags n))
          M.empty
          nodes
      stmtEdges = length [e | e <- fgEdges g, feKind e == EdgeStatement]
      bodyEdges = length [e | e <- fgEdges g, feKind e == EdgeBody]
      -- Headline theorems: sink theorems (low in-degree, high out-degree) near
      -- the bottom of the file, plus high-centrality defs.
      theorems = [n | n <- nodes, fnKind n `elem` [KTheorem, KLemma]]
      scoredHeadlines =
        take 15
          ( sortOn
              ( \n ->
                  ( Down (if null (fnUsedBy n) then (1 :: Int) else 0)
                  , Down (length (nubOrd (fnStatementUses n <> fnBodyUses n)))
                  , Down (fnStartLine n)
                  )
              )
              (if null theorems then nodes else theorems)
          )
      flagged =
        take 50
          ( sortOn
              ( \n ->
                  ( minimum (map flagSeverity (fnFlags n))
                  , Down (length (fnUsedBy n))
                  , fnStartLine n
                  )
              )
              [n | n <- nodes, not (null (fnFlags n))]
          )
   in GraphSummary
        { gsProver = fgProver g
        , gsRoot = fgRoot g
        , gsIsSingleFile = fgIsSingleFile g
        , gsFileCount = length (fgFiles g)
        , gsNodeCount = M.size (fgNodes g)
        , gsEdgeCount = length (fgEdges g)
        , gsStatementEdgeCount = stmtEdges
        , gsBodyEdgeCount = bodyEdges
        , gsKindCounts = kindCounts
        , gsFlagCounts = flagCounts
        , gsFileFlags = fgFileFlags g
        , gsHeadlines = scoredHeadlines
        , gsFlaggedNodes = flagged
        }

matchesEdgeFilter :: EdgeFilter -> EdgeKind -> Bool
matchesEdgeFilter ef ek = case ef of
  EdgesAll -> True
  EdgesStatement -> ek == EdgeStatement
  EdgesBody -> ek == EdgeBody

outNeighbors :: EdgeFilter -> ForensicsNode -> [Text]
outNeighbors ef n = nubOrd $ case ef of
  EdgesAll -> fnStatementUses n <> fnBodyUses n
  EdgesStatement -> fnStatementUses n
  EdgesBody -> fnBodyUses n

-- | Slice a focused subgraph around one or more focus declarations.
sliceSubgraph :: ForensicsGraph -> SliceQuery -> SubgraphResult
sliceSubgraph g q =
  let seeds = nubOrd (mapMaybe (resolveNodeId g) (sqFocus q))
      maxDepth = max 0 (min 8 (sqDepth q))
      limit = max 1 (min 500 (sqLimit q))
      kindOk n = null (sqKinds q) || fnKind n `elem` sqKinds q
      -- Precompute reverse adjacency filtered by EdgeFilter once for DirForward/DirBoth
      revMap =
        if sqDir q == DirBackward
          then M.empty
          else
            foldl'
              ( \mp e ->
                  if matchesEdgeFilter (sqEdgeFilter q) (feKind e)
                    then M.insertWith (<>) (feTo e) [feFrom e] mp
                    else mp
              )
              M.empty
              (fgEdges g)
      neighborsOf nid = case M.lookup nid (fgNodes g) of
        Nothing -> []
        Just n ->
          let outs = outNeighbors (sqEdgeFilter q) n
              ins = nubOrd (M.findWithDefault [] nid revMap)
           in case sqDir q of
                DirBackward -> outs
                DirForward -> ins
                DirBoth -> nubOrd (outs <> ins)
      -- Full BFS up to maxDepth to get total reachable count and ordered list
      bfs visited acc Seq.Empty = (reverse acc, S.size visited)
      bfs visited acc ((nid, d) Seq.:<| rest) =
        let nexts =
              if d < maxDepth
                then
                  [ nb
                  | nb <- neighborsOf nid
                  , S.notMember nb visited
                  , Just nbNode <- [M.lookup nb (fgNodes g)]
                  , kindOk nbNode
                  ]
                else []
            visited' = foldl' (flip S.insert) visited nexts
            rest' = foldl' (\s nb -> s Seq.|> (nb, d + 1)) rest nexts
         in bfs visited' (nid : acc) rest'
      initVisited = S.fromList seeds
      initQueue = Seq.fromList [(s, 0 :: Int) | s <- seeds]
      (allReached, totalReach) = bfs initVisited [] initQueue
      keptIds = take limit allReached
      keptSet = S.fromList keptIds
      keptNodes = mapMaybe (`M.lookup` fgNodes g) keptIds
      keptEdges =
        [ e
        | e <- fgEdges g
        , matchesEdgeFilter (sqEdgeFilter q) (feKind e)
        , S.member (feFrom e) keptSet
        , S.member (feTo e) keptSet
        ]
   in SubgraphResult
        { srFocus = seeds
        , srNodes = keptNodes
        , srEdges = keptEdges
        , srTruncated = totalReach > length keptIds
        , srTotalReachable = totalReach
        }

-- | Find the shortest dependency path from @fromRaw@ to @toRaw@.
-- First searches directed dependency edges (@from@ uses ... uses @to@).
-- When @allowUndirected@ is True and no directed path exists, falls back to an
-- undirected search so humans can still see shared ancestors/descendants.
findShortestPath :: ForensicsGraph -> Text -> Text -> EdgeFilter -> Bool -> PathResult
findShortestPath g fromRaw toRaw ef allowUndirected =
  let mFrom = resolveNodeId g fromRaw
      mTo = resolveNodeId g toRaw
      fromId = fromMaybe fromRaw mFrom
      toId = fromMaybe toRaw mTo
   in case (mFrom, mTo) of
        (Just s, Just t) ->
          if s == t
            then
              PathResult s t True True [] (mapMaybe (`M.lookup` fgNodes g) [s])
            else
              let dirAdj = buildAdj False
               in case bfsPath dirAdj s t of
                    Just steps -> mkResult s t True steps
                    Nothing
                      | allowUndirected ->
                          let undirAdj = buildAdj True
                           in case bfsPath undirAdj s t of
                                Just steps -> mkResult s t False steps
                                Nothing -> PathResult s t False True [] []
                      | otherwise -> PathResult s t False True [] []
        _ -> PathResult fromId toId False True [] []
  where
    buildAdj undir =
      let raw =
            foldl'
              ( \mp e ->
                  if matchesEdgeFilter ef (feKind e)
                    then
                      let mp1 = M.insertWith (<>) (feFrom e) [(feTo e, feKind e, False)] mp
                       in if undir
                            then M.insertWith (<>) (feTo e) [(feFrom e, feKind e, True)] mp1
                            else mp1
                    else mp
              )
              M.empty
              (fgEdges g)
       in M.map (sortOn (\(_, ek, rev) -> (rev, ek))) raw
    bfsPath adj start goal = go (S.singleton start) M.empty (Seq.singleton start)
      where
        go _ _ Seq.Empty = Nothing
        go seen parent (cur Seq.:<| rest)
          | cur == goal = Just (reconstruct parent start goal)
          | otherwise =
              let nexts =
                    [ (nb, ek, rev)
                    | (nb, ek, rev) <- M.findWithDefault [] cur adj
                    , S.notMember nb seen
                    ]
                  (seen', parent', rest') =
                    foldl'
                      ( \(sn, pr, q) (nb, ek, rev) ->
                          if S.member nb sn
                            then (sn, pr, q)
                            else
                              let step =
                                    if rev
                                      then PathStep nb cur ek True
                                      else PathStep cur nb ek False
                               in (S.insert nb sn, M.insert nb (cur, step) pr, q Seq.|> nb)
                      )
                      (seen, parent, rest)
                      nexts
               in go seen' parent' rest'
    reconstruct parent start goal = reverse (walk goal)
      where
        walk cur
          | cur == start = []
          | otherwise = case M.lookup cur parent of
              Nothing -> []
              Just (prev, step) -> step : walk prev
    mkResult s t directed steps =
      let ids = nubOrd (s : concatMap (\st -> [psFrom st, psTo st]) steps <> [t])
          ns = mapMaybe (`M.lookup` fgNodes g) ids
       in PathResult s t True directed steps ns

-- | Compute the full transitive dependency cone of @targetRaw@ and surface
-- every integrity-relevant node (@axiom@, @sorry@, @unsafe@, @native_decide@,
-- @classical@, and thin @alias_def@ definitions) it depends on.
computeTrustCone :: ForensicsGraph -> Text -> Maybe TrustCone
computeTrustCone g targetRaw = do
  tid <- resolveNodeId g targetRaw
  let distMap = bfsDist (M.singleton tid (0 :: Int)) (Seq.singleton (tid, 0))
      nodesWithDist =
        [ (d, n)
        | (nid, d) <- M.toList distMap
        , Just n <- [M.lookup nid (fgNodes g)]
        ]
      ordered = map snd (sortOn (\(d, n) -> (d, fnStartLine n)) nodesWithDist)
      withFlag fl = [fnId n | n <- ordered, fl `elem` fnFlags n]
      aliases =
        [ (fnId n, fnAliasTargets n)
        | n <- ordered
        , FlagAliasDef `elem` fnFlags n
        ]
  pure
    TrustCone
      { tcTarget = tid
      , tcReachableCount = M.size distMap
      , tcAxioms = withFlag FlagAxiom
      , tcSorries = withFlag FlagSorry
      , tcUnsafes = withFlag FlagUnsafe
      , tcNativeDecides = withFlag FlagNativeDecide
      , tcClassicals = withFlag FlagClassical
      , tcAliasDefs = aliases
      }
  where
    bfsDist seen Seq.Empty = seen
    bfsDist seen ((cur, d) Seq.:<| rest) =
      let nexts = case M.lookup cur (fgNodes g) of
            Nothing -> []
            Just n -> [nb | nb <- outNeighbors EdgesAll n, M.notMember nb seen]
          seen' = foldl' (\m nb -> M.insert nb (d + 1) m) seen nexts
          rest' = foldl' (\q nb -> q Seq.|> (nb, d + 1)) rest nexts
       in bfsDist seen' rest'

-- | Aggregate declarations into a namespace/module macro graph so massive
-- files (e.g. 4,000+ declarations) have an immediately legible overview.
namespaceOverview :: ForensicsGraph -> NamespaceOverview
namespaceOverview g =
  let nodes = mapMaybe (`M.lookup` fgNodes g) (fgOrder g)
      grouped = foldl' (\mp n -> M.insertWith (<>) (fnNamespace n) [n] mp) M.empty nodes
      nsNodes =
        sortOn
          (Down . nnDeclCount)
          [ let decls = reverse revDecls
                thmCnt = length [n | n <- decls, fnKind n `elem` [KTheorem, KLemma]]
                defCnt = length [n | n <- decls, fnKind n `elem` [KDef, KAbbrev, KStructure, KInductive, KClass]]
                flgCnt = length [n | n <- decls, not (null (fnFlags n))]
                flgMap =
                  foldl'
                    (\m n -> foldl' (\m' f -> M.insertWith (+) (flagText f) 1 m') m (fnFlags n))
                    M.empty
                    decls
                top =
                  take 6
                    ( map fnId
                        ( sortOn
                            (\n -> (Down (if null (fnFlags n) then (0 :: Int) else 1), Down (length (fnUsedBy n)), Down (length (fnStatementUses n <> fnBodyUses n))))
                            decls
                        )
                    )
             in NamespaceNode nm (length decls) thmCnt defCnt flgCnt flgMap top
          | (nm, revDecls) <- M.toList grouped
          ]
      edgeCounts =
        foldl'
          ( \mp e ->
              case (M.lookup (feFrom e) (fgNodes g), M.lookup (feTo e) (fgNodes g)) of
                (Just a, Just b)
                  | fnNamespace a /= fnNamespace b ->
                      let key = (fnNamespace a, fnNamespace b)
                          inc = case feKind e of
                            EdgeStatement -> (1 :: Int, 0 :: Int)
                            EdgeBody -> (0, 1)
                       in M.insertWith (\(s1, b1) (s2, b2) -> (s1 + s2, b1 + b2)) key inc mp
                _ -> mp
          )
          M.empty
          (fgEdges g)
      nsEdges =
        sortOn
          (\e -> Down (neStatementCount e + neBodyCount e))
          [NamespaceEdge a b sc bc | ((a, b), (sc, bc)) <- M.toList edgeCounts]
   in NamespaceOverview nsNodes nsEdges

-- | Search declarations by substring (name/statement), kind, flag, or namespace.
searchNodes :: ForensicsGraph -> Maybe Text -> Maybe Kind -> Maybe NodeFlag -> Maybe Text -> Int -> [ForensicsNode]
searchNodes g mQuery mKind mFlag mNs limit =
  let qLower = T.toLower . T.strip <$> mQuery
      matches n =
        maybe True (\k -> fnKind n == k) mKind
          && maybe True (\f -> f `elem` fnFlags n) mFlag
          && maybe True (\ns -> fnNamespace n == ns || (ns <> ".") `T.isPrefixOf` fnNamespace n) mNs
          && maybe True (\q -> T.null q || q `T.isInfixOf` T.toLower (fnName n) || q `T.isInfixOf` T.toLower (fnStatement n)) qLower
      candidates = [n | nid <- fgOrder g, Just n <- [M.lookup nid (fgNodes g)], matches n]
      ranked = case qLower of
        Just q | not (T.null q) ->
          sortOn
            ( \n ->
                ( if T.toLower (fnShortName n) == q
                    then (0 :: Int)
                    else if T.toLower (fnName n) == q
                      then 1
                      else if q `T.isInfixOf` T.toLower (fnShortName n)
                        then 2
                        else if q `T.isInfixOf` T.toLower (fnName n)
                          then 3
                          else 4
                , Down (length (fnUsedBy n))
                , fnStartLine n
                )
            )
            candidates
        _ ->
          sortOn
            (\n -> (Down (length (fnFlags n)), Down (length (fnUsedBy n)), fnStartLine n))
            candidates
   in take (max 1 (min 200 limit)) ranked

-- | Full forensic dossier for one declaration: source lines, split dependencies,
-- callers, and transitive trust cone.
nodeDetail :: ForensicsGraph -> Text -> Maybe NodeDetail
nodeDetail g rawId = do
  nid <- resolveNodeId g rawId
  n <- M.lookup nid (fgNodes g)
  trust <- computeTrustCone g nid
  let srcVec = M.findWithDefault V.empty (fnFile n) (fgSourceLines g)
      startIdx = max 0 (fnStartLine n - 1)
      endIdx = min (V.length srcVec - 1) (min (startIdx + 199) (fnEndLine n - 1))
      srcLines = [(i + 1, srcVec V.! i) | i <- [startIdx .. endIdx], i < V.length srcVec]
      stmtTargets = mapMaybe (`M.lookup` fgNodes g) (fnStatementUses n)
      bodyTargets = mapMaybe (`M.lookup` fgNodes g) (fnBodyUses n)
      callers = mapMaybe (`M.lookup` fgNodes g) (fnUsedBy n)
  pure
    NodeDetail
      { ndNode = n
      , ndSource = srcLines
      , ndStatementTargets = stmtTargets
      , ndBodyTargets = bodyTargets
      , ndCallers = callers
      , ndTrust = trust
      }

-- Exporters & Renderers ------------------------------------------------

subgraphToDot :: SubgraphResult -> Text
subgraphToDot r =
  T.unlines $
    [ "digraph Forensics {"
    , "  rankdir=TB;"
    , "  node [shape=box, style=\"rounded,filled\", fontname=\"Helvetica\"];"
    ]
      <> map renderNode (srNodes r)
      <> map renderEdge (srEdges r)
      <> ["}"]
  where
    focusSet = S.fromList (srFocus r)
    renderNode n =
      let fill =
            if any ((== SeverityCritical) . flagSeverity) (fnFlags n)
              then "#fde2df"
              else if FlagAliasDef `elem` fnFlags n
                then "#fff3cd"
                else case fnKind n of
                  KTheorem -> "#e3effc"
                  KLemma -> "#e3effc"
                  KDef -> "#e6f4ea"
                  KAbbrev -> "#e6f4ea"
                  _ -> "#f2f2ef"
          pen = if S.member (fnId n) focusSet then ", penwidth=2.5" else ""
          fl = if null (fnFlags n) then "" else "\\n[" <> T.intercalate "," (map flagText (fnFlags n)) <> "]"
          lbl = escDot (kindText (fnKind n) <> " " <> fnShortName n <> fl)
       in "  " <> quoteDot (fnId n) <> " [label=" <> quoteDot lbl <> ", fillcolor=\"" <> fill <> "\"" <> pen <> "];"
    renderEdge e =
      let style = case feKind e of
            EdgeStatement -> "[color=\"#2f6db5\", label=\"stmt\"]"
            EdgeBody -> "[color=\"#b86e00\", style=dashed, label=\"body\"]"
       in "  " <> quoteDot (feFrom e) <> " -> " <> quoteDot (feTo e) <> " " <> style <> ";"
    escDot = T.replace "\"" "\\\"" . T.replace "\\" "\\\\"
    quoteDot t = "\"" <> escDot t <> "\""

subgraphToMermaid :: SubgraphResult -> Text
subgraphToMermaid r =
  T.unlines $
    ["flowchart TD"]
      <> map renderNode (srNodes r)
      <> map renderEdge (srEdges r)
  where
    idMap = M.fromList (zip (map fnId (srNodes r)) [0 :: Int ..])
    mid nid = "n" <> T.pack (show (M.findWithDefault 0 nid idMap))
    escMerm = T.replace "\"" "'" . T.replace "\n" " "
    renderNode n =
      let fl = if null (fnFlags n) then "" else " [" <> T.intercalate ", " (map flagText (fnFlags n)) <> "]"
          lbl = escMerm (kindText (fnKind n) <> " " <> fnShortName n <> fl)
       in "  " <> mid (fnId n) <> "[\"" <> lbl <> "\"]"
    renderEdge e =
      let arrow = case feKind e of
            EdgeStatement -> " -->|stmt| "
            EdgeBody -> " -.->|body| "
       in "  " <> mid (feFrom e) <> arrow <> mid (feTo e)

renderTextSummary :: ForensicsGraph -> Text
renderTextSummary g =
  let s = summarizeGraph g
      ov = namespaceOverview g
   in T.unlines $
        [ "=== Fisher Proof Forensics (" <> proverText (gsProver s) <> ") ==="
        , "Target:       " <> T.pack (gsRoot s)
        , "Files:        " <> T.pack (show (gsFileCount s))
        , "Declarations: " <> T.pack (show (gsNodeCount s))
        , "Edges:        " <> T.pack (show (gsEdgeCount s))
            <> " (" <> T.pack (show (gsStatementEdgeCount s)) <> " statement, "
            <> T.pack (show (gsBodyEdgeCount s)) <> " body)"
        , "File flags:   " <> T.pack (show (length (gsFileFlags s)))
        ]
          <> ["  [" <> fileFlagKindText (ffKind f) <> "] " <> T.pack (ffFile f) <> ":" <> T.pack (show (ffLine f)) <> " " <> ffText f | f <- take 15 (gsFileFlags s)]
          <> [ ""
             , "Declaration flags:"
             ]
          <> ( if M.null (gsFlagCounts s)
                 then ["  (none)"]
                 else ["  " <> k <> ": " <> T.pack (show v) | (k, v) <- M.toList (gsFlagCounts s)]
             )
          <> [ ""
             , "Namespaces (" <> T.pack (show (length (noNodes ov))) <> "):"
             ]
          <> [ "  " <> nnName ns <> " — " <> T.pack (show (nnDeclCount ns)) <> " decls ("
                 <> T.pack (show (nnTheoremCount ns)) <> " thm, "
                 <> T.pack (show (nnDefCount ns)) <> " def, "
                 <> T.pack (show (nnFlaggedCount ns)) <> " flagged)"
             | ns <- take 12 (noNodes ov)
             ]
          <> [ ""
             , "Headline declarations:"
             ]
          <> [ "  " <> fnId n <> " (" <> kindText (fnKind n) <> ", L" <> T.pack (show (fnStartLine n)) <> ")"
                 <> if null (fnFlags n) then "" else " [" <> T.intercalate "," (map flagText (fnFlags n)) <> "]"
             | n <- take 10 (gsHeadlines s)
             ]
          <> ( if null (gsFlaggedNodes s)
                 then []
                 else
                   ""
                     : "Top flagged declarations:"
                     : [ "  " <> fnId n <> " (" <> kindText (fnKind n) <> ", L" <> T.pack (show (fnStartLine n)) <> ") ["
                           <> T.intercalate "," (map flagText (fnFlags n)) <> "]"
                           <> if null (fnAliasTargets n) then "" else " -> " <> T.intercalate ", " (fnAliasTargets n)
                       | n <- take 15 (gsFlaggedNodes s)
                       ]
             )

renderTrustReport :: ForensicsGraph -> TrustCone -> Text
renderTrustReport g tc =
  let mNode = M.lookup (tcTarget tc) (fgNodes g)
      header = case mNode of
        Nothing -> tcTarget tc
        Just n -> fnId n <> " (" <> kindText (fnKind n) <> ", " <> T.pack (fnFile n) <> ":" <> T.pack (show (fnStartLine n)) <> "-" <> T.pack (show (fnEndLine n)) <> ")"
   in T.unlines $
        [ "=== Trust Cone: " <> header <> " ==="
        , "Transitively reachable declarations: " <> T.pack (show (tcReachableCount tc))
        , "Axioms (" <> T.pack (show (length (tcAxioms tc))) <> "):         " <> listOrNone (tcAxioms tc)
        , "Sorries (" <> T.pack (show (length (tcSorries tc))) <> "):        " <> listOrNone (tcSorries tc)
        , "Unsafes (" <> T.pack (show (length (tcUnsafes tc))) <> "):        " <> listOrNone (tcUnsafes tc)
        , "native_decide (" <> T.pack (show (length (tcNativeDecides tc))) <> "):  " <> listOrNone (tcNativeDecides tc)
        , "Classical (" <> T.pack (show (length (tcClassicals tc))) <> "):      " <> listOrNone (tcClassicals tc)
        , "Alias defs (" <> T.pack (show (length (tcAliasDefs tc))) <> "):"
        ]
          <> ( if null (tcAliasDefs tc)
                 then ["  (none)"]
                 else ["  " <> k <> " := " <> T.intercalate ", " ts | (k, ts) <- take 25 (tcAliasDefs tc)]
             )
          <> case mNode of
            Nothing -> []
            Just n ->
              [ ""
              , "Direct statement uses (" <> T.pack (show (length (fnStatementUses n))) <> "): " <> listOrNone (fnStatementUses n)
              , "Direct body uses (" <> T.pack (show (length (fnBodyUses n))) <> "):      " <> listOrNone (fnBodyUses n)
              , "Direct callers (" <> T.pack (show (length (fnUsedBy n))) <> "):        " <> listOrNone (take 20 (fnUsedBy n))
              ]
  where
    listOrNone [] = "(none)"
    listOrNone xs = T.intercalate ", " (take 20 xs) <> if length xs > 20 then " (+" <> T.pack (show (length xs - 20)) <> " more)" else ""

renderPathReport :: ForensicsGraph -> PathResult -> Text
renderPathReport _ pr
  | not (prFound pr) =
      "No dependency path found from " <> prFrom pr <> " to " <> prTo pr <> "."
  | null (prSteps pr) =
      prFrom pr <> " == " <> prTo pr <> " (0 hops)."
  | otherwise =
      T.unlines $
        [ "=== Shortest " <> (if prDirected pr then "directed" else "undirected")
            <> " path (" <> T.pack (show (length (prSteps pr))) <> " hops) ==="
        ]
          <> [ "  " <> psFrom s <> (if psReverse s then " <-[" else " -[") <> edgeKindText (psEdgeKind s) <> (if psReverse s then "]- " else "]-> ") <> psTo s
             | s <- prSteps pr
             ]
