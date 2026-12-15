-- | @fisher forensics@: static proof-forensics CLI over a Lean 4 file or
-- project directory. Prints a human-readable integrity summary, inspects a
-- target declaration's trust cone, traces shortest dependency paths between
-- two declarations, or exports a subgraph as JSON, Graphviz DOT, or Mermaid.
module Fisher.Cli.Forensics
  ( ForensicsFormat (..)
  , ForensicsCliOpts (..)
  , defaultForensicsCliOpts
  , forensicsOptsParser
  , runForensicsCli
  , forensicsMain
  ) where

import Data.Aeson (object, (.=))
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy.Char8 as BLC
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.Directory (doesFileExist, getCurrentDirectory)
import System.FilePath (isRelative, (</>))
import Options.Applicative
  ( Parser
  , auto
  , eitherReader
  , help
  , long
  , metavar
  , option
  , optional
  , showDefault
  , strArgument
  , strOption
  , switch
  , value
  )
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

import Fisher.Knowledge
  ( ClaimRecord (..)
  , FormalProofInput (..)
  , KnowledgeError (..)
  , RecallPriority (..)
  , captureFormalProof
  , citationPill
  , defaultKnowledgeDbPath
  , withKnowledgeStore
  )
import Fisher.Paths (ensureFisherHome)
import Fisher.Search.Forensics
  ( EdgeFilter (..)
  , ForensicsEdge (..)
  , ForensicsGraph (..)
  , ForensicsNode (..)
  , GraphSummary (..)
  , PathResult (..)
  , PathStep (..)
  , SliceDirection (..)
  , SliceQuery (..)
  , SubgraphResult (..)
  , TrustCone (..)
  , analyzePath
  , computeTrustCone
  , defaultSliceQuery
  , findShortestPath
  , namespaceOverview
  , nodeDetail
  , renderPathReport
  , renderTextSummary
  , renderTrustReport
  , resolveNodeId
  , sliceSubgraph
  , subgraphToDot
  , subgraphToMermaid
  , summarizeGraph
  )

data ForensicsFormat = FmtText | FmtJson | FmtDot | FmtMermaid
  deriving (Eq, Show)

data ForensicsCliOpts = ForensicsCliOpts
  { foPath :: !FilePath
  , foTarget :: !(Maybe Text)
  , foFrom :: !(Maybe Text)
  , foTo :: !(Maybe Text)
  , foUndirected :: !Bool
  , foDir :: !SliceDirection
  , foDepth :: !Int
  , foEdgeFilter :: !EdgeFilter
  , foLimit :: !Int
  , foFormat :: !ForensicsFormat
  , foRecordClaim :: !Bool
  }
  deriving (Eq, Show)

defaultForensicsCliOpts :: FilePath -> ForensicsCliOpts
defaultForensicsCliOpts p =
  ForensicsCliOpts
    { foPath = p
    , foTarget = Nothing
    , foFrom = Nothing
    , foTo = Nothing
    , foUndirected = False
    , foDir = DirBackward
    , foDepth = 2
    , foEdgeFilter = EdgesAll
    , foLimit = 80
    , foFormat = FmtText
    , foRecordClaim = False
    }

forensicsOptsParser :: Parser ForensicsCliOpts
forensicsOptsParser =
  ForensicsCliOpts
    <$> strArgument (metavar "PATH" <> help "Lean 4 file (.lean) or project directory to analyze")
    <*> optional (T.pack <$> strOption (long "target" <> metavar "DECL" <> help "Inspect a declaration's trust cone and dependency neighborhood"))
    <*> optional (T.pack <$> strOption (long "from" <> metavar "DECL" <> help "Start declaration for shortest-path search (use with --to)"))
    <*> optional (T.pack <$> strOption (long "to" <> metavar "DECL" <> help "End declaration for shortest-path search (use with --from)"))
    <*> switch (long "undirected" <> help "Allow undirected fallback when no directed path exists")
    <*> option (eitherReader parseDir)
          (long "dir" <> metavar "DIR" <> value DirBackward <> showDefault <> help "Subgraph direction: backward | forward | both")
    <*> option auto
          (long "depth" <> metavar "N" <> value 2 <> showDefault <> help "Max BFS hop depth for --target subgraph export")
    <*> option (eitherReader parseEdge)
          (long "edge-kind" <> metavar "KIND" <> value EdgesAll <> showDefault <> help "Edge filter: all | statement | body")
    <*> option auto
          (long "limit" <> metavar "N" <> value 80 <> showDefault <> help "Max nodes in exported subgraph")
    <*> option (eitherReader parseFmt)
          (long "format" <> metavar "FMT" <> value FmtText <> showDefault <> help "Output format: text | json | dot | mermaid")
    <*> switch (long "record-claim" <> help "Mint a verified formal_proof claim in the Knowledge Graph (requires --target)")
  where
    parseDir = \case
      "backward" -> Right DirBackward
      "forward" -> Right DirForward
      "both" -> Right DirBoth
      other -> Left ("invalid --dir (expected backward, forward, or both): " <> other)
    parseEdge = \case
      "all" -> Right EdgesAll
      "statement" -> Right EdgesStatement
      "body" -> Right EdgesBody
      other -> Left ("invalid --edge-kind (expected all, statement, or body): " <> other)
    parseFmt = \case
      "text" -> Right FmtText
      "json" -> Right FmtJson
      "dot" -> Right FmtDot
      "mermaid" -> Right FmtMermaid
      other -> Left ("invalid --format (expected text, json, dot, or mermaid): " <> other)

-- | Execute @fisher forensics@ purely against a loaded or disk graph,
-- returning @Right outputText@ or @Left errorMessage@.
runForensicsCli :: ForensicsCliOpts -> IO (Either Text Text)
runForensicsCli opts = do
  eg <- analyzePath (foPath opts)
  pure $ case eg of
    Left err -> Left err
    Right g -> renderForGraph opts g

renderForGraph :: ForensicsCliOpts -> ForensicsGraph -> Either Text Text
renderForGraph opts g = case (foFrom opts, foTo opts) of
  (Just f, Just t) ->
    let pr = findShortestPath g f t (foEdgeFilter opts) (foUndirected opts)
        sub = pathToSubgraph pr
     in Right $ case foFormat opts of
          FmtText -> renderPathReport g pr
          FmtJson -> encodeJsonText pr
          FmtDot -> subgraphToDot sub
          FmtMermaid -> subgraphToMermaid sub
  (Just _, Nothing) -> Left "--from requires --to"
  (Nothing, Just _) -> Left "--to requires --from"
  (Nothing, Nothing) -> case foTarget opts of
    Just tgt ->
      case resolveNodeId g tgt of
        Nothing -> Left ("declaration not found: " <> tgt)
        Just nid ->
          let sq =
                (defaultSliceQuery [nid])
                  { sqDir = foDir opts
                  , sqDepth = foDepth opts
                  , sqEdgeFilter = foEdgeFilter opts
                  , sqLimit = foLimit opts
                  }
              sub = sliceSubgraph g sq
           in Right $ case foFormat opts of
                FmtText ->
                  case computeTrustCone g nid of
                    Just tc -> renderTrustReport g tc
                    Nothing -> "No trust cone available for " <> nid
                FmtJson ->
                  encodeJsonText
                    ( object
                        [ "detail" .= nodeDetail g nid
                        , "subgraph" .= sub
                        ]
                    )
                FmtDot -> subgraphToDot sub
                FmtMermaid -> subgraphToMermaid sub
    Nothing ->
      let summary = summarizeGraph g
          ov = namespaceOverview g
          topSeeds = take 3 (map fnId (gsHeadlines summary))
          sq =
            (defaultSliceQuery topSeeds)
              { sqDir = foDir opts
              , sqDepth = foDepth opts
              , sqEdgeFilter = foEdgeFilter opts
              , sqLimit = foLimit opts
              }
          sub = sliceSubgraph g sq
       in Right $ case foFormat opts of
            FmtText -> renderTextSummary g
            FmtJson -> encodeJsonText (object ["summary" .= summary, "overview" .= ov])
            FmtDot -> subgraphToDot sub
            FmtMermaid -> subgraphToMermaid sub
  where
    encodeJsonText :: A.ToJSON a => a -> Text
    encodeJsonText = T.pack . BLC.unpack . A.encode

    pathToSubgraph pr =
      SubgraphResult
        { srFocus = [prFrom pr, prTo pr]
        , srNodes = prNodes pr
        , srEdges = [ForensicsEdge (psFrom s) (psTo s) (psEdgeKind s) | s <- prSteps pr]
        , srTruncated = False
        , srTotalReachable = length (prNodes pr)
        }

forensicsMain :: ForensicsCliOpts -> IO ()
forensicsMain opts = do
  runForensicsCli opts >>= \case
    Right out -> do
      TIO.putStrLn out
      if foRecordClaim opts
        then recordForensicsClaim opts
        else pure ()
    Left err -> TIO.hPutStrLn stderr ("fisher forensics: " <> err) >> exitWith (ExitFailure 1)

recordForensicsClaim :: ForensicsCliOpts -> IO ()
recordForensicsClaim opts = case foTarget opts of
  Nothing -> do
    TIO.hPutStrLn stderr "fisher forensics: --record-claim requires --target DECL"
    exitWith (ExitFailure 1)
  Just tgt -> do
    eg <- analyzePath (foPath opts)
    case eg of
      Left err -> TIO.hPutStrLn stderr ("fisher forensics: " <> err) >> exitWith (ExitFailure 1)
      Right g ->
        case resolveNodeId g tgt >>= \nid -> (nid,) <$> computeTrustCone g nid of
          Nothing -> do
            TIO.hPutStrLn stderr ("fisher forensics: declaration not found for --record-claim: " <> tgt)
            exitWith (ExitFailure 1)
          Just (nid, tc) -> do
            fisherHome <- ensureFisherHome
            cwd <- getCurrentDirectory
            let basePath = if isRelative (foPath opts) then cwd </> foPath opts else foPath opts
            isF <- doesFileExist basePath
            let proofFile =
                  if isF
                    then basePath
                    else case Map.lookup nid (fgNodes g) of
                      Nothing -> basePath
                      Just node ->
                        let rel = fnFile node
                         in if isRelative rel then basePath </> rel else rel
                flags =
                  ["unsafe:" <> u | u <- tcUnsafes tc]
                    <> ["native_decide:" <> n | n <- tcNativeDecides tc]
                    <> ["classical:" <> c | c <- tcClassicals tc]
                    <> ["alias_def:" <> k | (k, _) <- tcAliasDefs tc]
                title = T.take 80 ("Lean 4 trust cone: " <> tcTarget tc)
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
            withKnowledgeStore (defaultKnowledgeDbPath fisherHome) cwd $ \ks ->
              captureFormalProof ks title inp RpHigh Nothing Nothing >>= \case
                Left (KnowledgeError e) ->
                  TIO.hPutStrLn stderr ("fisher forensics: failed to record claim: " <> e) >> exitWith (ExitFailure 1)
                Right rec ->
                  TIO.hPutStrLn stderr ("Recorded formal_proof claim " <> citationPill (crId rec) Nothing <> " (" <> crTitle rec <> ")")
