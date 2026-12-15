-- | @fisher claims@: CLI for Theorem Fisher's provenance-locked Knowledge Graph.
-- Supports querying, capturing verbatim file spans and figure revisions,
-- synthesizing and updating findings, and inspecting provenance cones.
module Fisher.Cli.Knowledge
  ( ClaimsOpts (..)
  , ClaimsCmd (..)
  , claimsOptsParser
  , claimsMain
  , renderClaimPretty
  ) where

import Data.Aeson (ToJSON)
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Options.Applicative
  ( Parser
  , auto
  , command
  , eitherReader
  , help
  , hsubparser
  , info
  , long
  , many
  , metavar
  , option
  , optional
  , progDesc
  , short
  , showDefault
  , some
  , strArgument
  , strOption
  , switch
  , value
  )
import System.Directory (getCurrentDirectory)
import System.Exit (ExitCode (..), exitWith)
import System.IO (stderr)

import Fisher.Knowledge
import Fisher.Paths (ensureFisherHome)

data ClaimsOpts = ClaimsOpts
  { coDbPath :: !(Maybe FilePath)
  , coWorkspace :: !(Maybe FilePath)
  , coJson :: !Bool
  , coCmd :: !ClaimsCmd
  }
  deriving (Eq, Show)

data ClaimsCmd
  = ClaimsList (Maybe KnowledgeType) (Maybe RecallPriority)
  | ClaimsSearch Text
  | ClaimsShow ClaimId Int
  | ClaimsCaptureFile FilePath Text Text (Maybe Int) RecallPriority
  | ClaimsCaptureFigure FilePath Text (Maybe Text) (Maybe ClaimId) RecallPriority
  | ClaimsAddFinding Text Text [ClaimId] RecallPriority
  | ClaimsUpdateFinding ClaimId (Maybe Text) (Maybe Text) (Maybe RecallPriority) [ClaimId] [ClaimId]
  | ClaimsDeleteFinding ClaimId Bool
  deriving (Eq, Show)

parseKindOpt :: String -> Either String KnowledgeType
parseKindOpt = either (Left . T.unpack) Right . parseKnowledgeType . T.pack

parsePrioOpt :: String -> Either String RecallPriority
parsePrioOpt = either (Left . T.unpack) Right . parseRecallPriority . T.pack

priorityOption :: RecallPriority -> Parser RecallPriority
priorityOption defP =
  option
    (eitherReader parsePrioOpt)
    ( long "priority"
        <> short 'p'
        <> metavar "PRIO"
        <> value defP
        <> showDefault
        <> help "Recall priority: low | medium | high"
    )

claimsOptsParser :: Parser ClaimsOpts
claimsOptsParser =
  ClaimsOpts
    <$> optional (strOption (long "db" <> metavar "PATH" <> help "Knowledge Graph SQLite DB path (default: <FISHER_HOME>/knowledge.sqlite)"))
    <*> optional (strOption (long "workspace" <> metavar "DIR" <> help "Workspace root for file verification (default: current directory)"))
    <*> switch (long "json" <> help "Emit machine-readable JSON output")
    <*> claimsCmdParser

claimsCmdParser :: Parser ClaimsCmd
claimsCmdParser =
  hsubparser $
    command "list"
      ( info
          ( ClaimsList
              <$> optional (option (eitherReader parseKindOpt) (long "kind" <> metavar "KIND" <> help "Filter by kind: evidence | finding | figure | live_data | formal_proof"))
              <*> optional (option (eitherReader parsePrioOpt) (long "min-priority" <> metavar "PRIO" <> help "Minimum recall priority: low | medium | high"))
          )
          (progDesc "List claims in the Knowledge Graph")
      )
      <> command "search"
        ( info
            (ClaimsSearch . T.pack <$> strArgument (metavar "QUERY" <> help "Natural-language search query"))
            (progDesc "Search claims by relevance")
        )
      <> command "show"
        ( info
            ( ClaimsShow
                <$> (ClaimId . T.pack <$> strArgument (metavar "CLAIM_ID" <> help "Claim ID (e.g. C-0123456789ab)"))
                <*> option auto (long "degree" <> metavar "N" <> value 0 <> showDefault <> help "Provenance expansion hops (0, 1, or -1 for full cone)")
            )
            (progDesc "Show a claim and optional provenance neighborhood")
        )
      <> command "capture-file"
        ( info
            ( ClaimsCaptureFile
                <$> strArgument (metavar "FILE" <> help "Workspace-relative text file path")
                <*> (T.pack <$> strOption (long "title" <> short 't' <> metavar "TITLE" <> help "Short claim title (<= 80 chars)"))
                <*> (T.pack <$> strOption (long "quote" <> short 'q' <> metavar "TEXT" <> help "Exact verbatim quote appearing uniquely in FILE"))
                <*> optional (option auto (long "page" <> metavar "N" <> help "Optional 1-indexed PDF page number"))
                <*> priorityOption RpLow
            )
            (progDesc "Capture a verbatim-verified file span as an evidence claim")
        )
      <> command "capture-figure"
        ( info
            ( ClaimsCaptureFigure
                <$> strArgument (metavar "FILE" <> help "Workspace-relative image/SVG figure path")
                <*> (T.pack <$> strOption (long "title" <> short 't' <> metavar "TITLE" <> help "Short figure title (<= 80 chars)"))
                <*> optional (T.pack <$> strOption (long "caption" <> metavar "TEXT" <> help "Optional figure description/caption"))
                <*> optional (ClaimId . T.pack <$> strOption (long "claim-id" <> metavar "ID" <> help "Existing figure claim ID to revise in place"))
                <*> priorityOption RpMedium
            )
            (progDesc "Capture or revise a workspace figure file claim")
        )
      <> command "add-finding"
        ( info
            ( ClaimsAddFinding
                <$> (T.pack <$> strOption (long "title" <> short 't' <> metavar "TITLE" <> help "Short finding headline (<= 80 chars)"))
                <*> (T.pack <$> strOption (long "content" <> short 'c' <> metavar "TEXT" <> help "Synthesized inference explaining what the evidence means"))
                <*> some (ClaimId . T.pack <$> strOption (long "source" <> short 's' <> metavar "CLAIM_ID" <> help "Backing claim ID (repeatable; >=2 claims or 1 canonical formal_proof/live_data)"))
                <*> priorityOption RpMedium
            )
            (progDesc "Add a synthesized finding backed by existing Knowledge Graph claims")
        )
      <> command "update-finding"
        ( info
            ( ClaimsUpdateFinding
                <$> (ClaimId . T.pack <$> strArgument (metavar "CLAIM_ID" <> help "Existing finding claim ID"))
                <*> optional (T.pack <$> strOption (long "title" <> short 't' <> metavar "TITLE" <> help "Replacement title"))
                <*> optional (T.pack <$> strOption (long "content" <> short 'c' <> metavar "TEXT" <> help "Updated finding inference"))
                <*> optional (option (eitherReader parsePrioOpt) (long "priority" <> short 'p' <> metavar "PRIO" <> help "Updated recall priority"))
                <*> many (ClaimId . T.pack <$> strOption (long "add-source" <> metavar "CLAIM_ID" <> help "Additional backing claim ID to append"))
                <*> many (ClaimId . T.pack <$> strOption (long "add-related" <> metavar "CLAIM_ID" <> help "Non-causal related claim ID to link"))
            )
            (progDesc "Revise a finding, append provenance sources, or link related claims")
        )
      <> command "delete-finding"
        ( info
            ( ClaimsDeleteFinding
                <$> (ClaimId . T.pack <$> strArgument (metavar "CLAIM_ID" <> help "Finding claim ID to delete"))
                <*> switch (long "force" <> help "Delete even if other findings cite this finding")
            )
            (progDesc "Delete a finding from the Knowledge Graph")
        )

printJson :: ToJSON a => a -> IO ()
printJson = BLC.putStrLn . encodePretty

renderClaimPretty :: ClaimRecord -> Text
renderClaimPretty c =
  T.unlines $
    [ citationPill (crId c) Nothing
        <> " ["
        <> renderKnowledgeType (crKind c)
        <> " | "
        <> renderRecallPriority (crPriority c)
        <> " | rev "
        <> T.pack (show (crRevision c))
        <> "] "
        <> crTitle c
    , "  " <> crContent c
    ]
      <> ["  sources: " <> T.intercalate ", " (map renderSourceBrief (crSources c)) | not (null (crSources c))]
      <> ["  related: " <> T.intercalate ", " (map unClaimId (crRelated c)) | not (null (crRelated c))]

renderSourceBrief :: ClaimSource -> Text
renderSourceBrief = \case
  CsClaim (ClaimId cid) -> cid
  CsFileSpan fp _ msl mel mpg ->
    T.pack fp
      <> maybe "" (\p -> " p." <> T.pack (show p)) mpg
      <> case (msl, mel) of
        (Just a, Just b) -> ":" <> T.pack (show a) <> (if a == b then "" else "-" <> T.pack (show b))
        _ -> ""
  CsFigureFile fp h -> T.pack fp <> " (sha256:" <> T.take 8 h <> ")"
  CsFormalProof prv decl fp _ ax sor flg ->
    prv <> ":" <> decl <> " @" <> T.pack fp <> " (sorries=" <> T.pack (show sor) <> ", axioms=" <> T.pack (show (length ax)) <> ", flags=" <> T.pack (show (length flg)) <> ")"
  CsRuntime rk rl _ -> rk <> ":" <> rl

claimsMain :: ClaimsOpts -> IO ()
claimsMain opts = do
  fisherHome <- ensureFisherHome
  cwd <- getCurrentDirectory
  let dbPath = fromMaybe (defaultKnowledgeDbPath fisherHome) (coDbPath opts)
      wsRoot = fromMaybe cwd (coWorkspace opts)
  withKnowledgeStore dbPath wsRoot $ \ks ->
    case coCmd opts of
      ClaimsList mKind mPrio ->
        queryClaims ks defaultClaimQuery {cqKind = mKind, cqMinPriority = mPrio} >>= handleQuery
      ClaimsSearch q ->
        queryClaims ks defaultClaimQuery {cqQuery = Just q} >>= handleQuery
      ClaimsShow cid deg ->
        queryClaims ks defaultClaimQuery {cqClaimIds = Just [cid], cqDegree = deg} >>= handleQuery
      ClaimsCaptureFile fp title quote mPage prio ->
        captureFileEvidence ks title [FileSpanInput fp quote mPage] prio Nothing Nothing >>= handleClaim
      ClaimsCaptureFigure fp title mCap mCid prio ->
        captureFigureFile ks title fp mCap prio mCid Nothing Nothing >>= handleClaim
      ClaimsAddFinding title content srcs prio ->
        addFinding ks title content srcs prio Nothing Nothing >>= handleClaim
      ClaimsUpdateFinding cid mTitle mContent mPrio addSrcs addRel ->
        updateFinding ks cid mTitle mContent mPrio addSrcs addRel >>= handleClaim
      ClaimsDeleteFinding cid force ->
        deleteFinding ks cid force >>= \case
          Left (KnowledgeError e) -> failErr e
          Right _ ->
            if coJson opts
              then printJson (True :: Bool)
              else TIO.putStrLn ("Deleted finding " <> unClaimId cid)
  where
    failErr msg = TIO.hPutStrLn stderr ("fisher claims: " <> msg) >> exitWith (ExitFailure 1)
    handleClaim = \case
      Left (KnowledgeError e) -> failErr e
      Right c ->
        if coJson opts
          then printJson c
          else TIO.putStr (renderClaimPretty c)
    handleQuery = \case
      Left (KnowledgeError e) -> failErr e
      Right qr ->
        if coJson opts
          then printJson qr
          else
            if null (qrClaims qr)
              then TIO.putStrLn "No matching claims."
              else do
                mapM_ (TIO.putStr . renderClaimPretty) (qrClaims qr)
                case qrWarning qr of
                  Just w -> TIO.putStrLn ("Warning: " <> w)
                  Nothing -> pure ()
