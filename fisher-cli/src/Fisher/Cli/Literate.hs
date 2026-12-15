-- | @fisher literate@: terminal inspection, hash-locked sidecar synthesis,
-- replayable top-to-bottom verification, zero-dependency Lean 4 macro
-- scaffolding, and code-first spec authoring guide.
module Fisher.Cli.Literate
  ( LiterateOpts (..)
  , LiterateCmd (..)
  , literateOptsParser
  , runLiterateCli
  , literateMain
  ) where

import Control.Applicative ((<|>))
import Control.Monad (unless)
import Data.Aeson (ToJSON, Value (..))
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.ByteString.Lazy as LBS
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Data.Time (getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Options.Applicative
  ( Parser
  , command
  , eitherReader
  , help
  , hsubparser
  , info
  , long
  , metavar
  , option
  , optional
  , progDesc
  , short
  , showDefault
  , strArgument
  , strOption
  , switch
  , value
  )
import System.Directory (doesDirectoryExist)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (stderr)
import Text.Read (readMaybe)

import Fisher.Config (getPath, loadConfigAt)
import Fisher.Paths (ensureFisherHome)
import Fisher.Search.Literate
  ( LiterateBlock (..)
  , LiterateDoc (..)
  , ProseSource (..)
  , SidecarAbstract (..)
  , SidecarEntry (..)
  , SidecarFile (..)
  , VerificationTier (..)
  , blockStatusText
  , buildLiterateDoc
  , docContentHash
  , emptySidecarFile
  , literateAuthoringGuide
  , loadSidecar
  , projectLiterateText
  , saveSidecar
  , scaffoldLiterateMacros
  , sidecarPathFor
  , verificationTierText
  )
import Fisher.Search.LiterateRun
  ( DiagEntry (..)
  , VerifyResult (..)
  , buildBatchSynthesisPrompt
  , parseSynthesisResponse
  , runHeadlessPrompt
  , verifyLiterateFile
  )

newtype LiterateOpts = LiterateOpts
  { loCmd :: LiterateCmd
  }
  deriving (Eq, Show)

data LiterateCmd
  = LitInspect
      { liPath :: !FilePath
      , liFile :: !(Maybe FilePath)
      , liGranularity :: !Int
      , liProsaicness :: !Int
      , liJson :: !Bool
      }
  | LitSynthesize
      { lsPath :: !FilePath
      , lsFile :: !(Maybe FilePath)
      , lsStaleOnly :: !Bool
      , lsInRepo :: !Bool
      }
  | LitVerify
      { lvPath :: !FilePath
      , lvFile :: !(Maybe FilePath)
      , lvParanoid :: !Bool
      , lvJson :: !Bool
      }
  | LitInitMacros
      { limDir :: !FilePath
      }
  | LitGuide
  deriving (Eq, Show)

parseAxis :: String -> String -> Either String Int
parseAxis name raw =
  case readMaybe (T.unpack (T.strip (T.pack raw))) of
    Just n | n >= 0 && n <= 2 -> Right n
    _ -> Left ("invalid --" <> name <> " (expected 0, 1, or 2): " <> raw)

literateOptsParser :: Parser LiterateOpts
literateOptsParser = LiterateOpts <$> literateCmdParser

literateCmdParser :: Parser LiterateCmd
literateCmdParser =
  hsubparser $
    command "inspect"
      ( info
          ( LitInspect
              <$> strArgument (metavar "PATH" <> help "Lean 4 file (.lean) or Lake project directory")
              <*> optional (strOption (long "file" <> short 'f' <> metavar "REL" <> help "Active .lean file when PATH is a directory"))
              <*> option
                    (eitherReader (parseAxis "granularity"))
                    (long "granularity" <> short 'g' <> metavar "0..2" <> value 1 <> showDefault <> help "Granularity level: 0 (abstract), 1 (outline), 2 (full)")
              <*> option
                    (eitherReader (parseAxis "prosaicness"))
                    (long "prosaicness" <> short 'p' <> metavar "0..2" <> value 0 <> showDefault <> help "Prosaicness level: 0 (English), 1 (spec), 2 (Lean)")
              <*> switch (long "json" <> help "Emit machine-readable LiterateDoc JSON")
          )
          (progDesc "Project a Lean 4 file or project at the chosen Granularity x Prosaicness")
      )
      <> command "synthesize"
        ( info
            ( LitSynthesize
                <$> strArgument (metavar "PATH" <> help "Lean 4 file (.lean) or Lake project directory")
                <*> optional (strOption (long "file" <> short 'f' <> metavar "REL" <> help "Active .lean file when PATH is a directory"))
                <*> switch (long "stale-only" <> help "Only synthesize declarations with missing or stale sidecar prose")
                <*> switch (long "in-repo" <> help "Write sidecar to <repo>/.fisher/literate.json instead of $FISHER_HOME/literate/")
            )
            (progDesc "Synthesize hash-locked natural-language and spec prose into the sidecar cache")
        )
      <> command "verify"
        ( info
            ( LitVerify
                <$> strArgument (metavar "PATH" <> help "Lean 4 file (.lean) or Lake project directory")
                <*> optional (strOption (long "file" <> short 'f' <> metavar "REL" <> help "Active .lean file when PATH is a directory"))
                <*> switch (long "paranoid" <> help "Run strict paranoid verification (fisher.literate.paranoidCommand, comparator, or lean4checker)")
                <*> switch (long "json" <> help "Emit machine-readable VerifyResult JSON")
            )
            (progDesc "Run replayable top-to-bottom kernel or paranoid verification")
        )
      <> command "init-macros"
        ( info
            ( LitInitMacros
                <$> strArgument (metavar "DIR" <> value "." <> showDefault <> help "Existing Lean 4 project directory")
            )
            (progDesc "Scaffold zero-dependency FisherLiterate.lean macros into an existing Lean 4 project")
        )
      <> command "guide"
        ( info
            (pure LitGuide)
            (progDesc "Print the 4-step workflow guide for code-first readable specs")
        )

-- | Execute a @fisher literate@ command against @fisherHome@, returning
-- @Right (passed, stdoutText)@ or @Left errorMessage@.
runLiterateCli :: FilePath -> LiterateOpts -> IO (Either Text (Bool, Text))
runLiterateCli fisherHome opts = case loCmd opts of
  LitInspect path mFile gran prose asJson ->
    runInspect fisherHome path mFile gran prose asJson
  LitSynthesize path mFile staleOnly inRepo ->
    runSynthesize fisherHome path mFile staleOnly inRepo
  LitVerify path mFile useParanoid asJson ->
    runVerify fisherHome path mFile useParanoid asJson
  LitInitMacros dir ->
    runInitMacros dir
  LitGuide ->
    pure (Right (True, literateAuthoringGuide))

literateMain :: LiterateOpts -> IO ()
literateMain opts = do
  fisherHome <- case loCmd opts of
    LitGuide -> pure ""
    LitInitMacros _ -> pure ""
    _ -> ensureFisherHome
  runLiterateCli fisherHome opts >>= \case
    Left err -> do
      TIO.hPutStrLn stderr ("fisher literate: " <> err)
      exitWith (ExitFailure 1)
    Right (ok, out) -> do
      unless (T.null out) $
        if "\n" `T.isSuffixOf` out
          then TIO.putStr out
          else TIO.putStrLn out
      unless ok (exitWith (ExitFailure 1))

runInspect :: FilePath -> FilePath -> Maybe FilePath -> Int -> Int -> Bool -> IO (Either Text (Bool, Text))
runInspect fisherHome path mFile gran prose asJson = do
  eDoc <- buildLiterateDoc fisherHome path mFile
  pure $ case eDoc of
    Left err -> Left err
    Right doc ->
      let out =
            if asJson
              then encodePrettyText doc
              else projectLiterateText gran prose doc
       in Right (True, out)

runSynthesize :: FilePath -> FilePath -> Maybe FilePath -> Bool -> Bool -> IO (Either Text (Bool, Text))
runSynthesize fisherHome path mFile staleOnly inRepo = do
  eDoc <- buildLiterateDoc fisherHome path mFile
  case eDoc of
    Left err -> pure (Left err)
    Right doc -> do
      let needsRefresh src = src `elem` [ProseSidecarStale, ProseFallback]
          targetBlocks
            | staleOnly = [b | b <- ldBlocks doc, needsRefresh (lbProseSource b)]
            | otherwise = [b | b <- ldBlocks doc, lbProseSource b /= ProseInSource]
          abstractNeedsSynth
            | staleOnly = needsRefresh (ldAbstractSource doc)
            | otherwise = ldAbstractSource doc /= ProseInSource
      if null targetBlocks && not abstractNeedsSynth
        then
          pure
            ( Right
                ( True
                , "Nothing to synthesize; all prose for "
                    <> T.pack (ldActiveFile doc)
                    <> " is already up to date."
                )
            )
        else do
          isDir <- doesDirectoryExist (ldRoot doc)
          let activeAbs = if isDir then ldRoot doc </> ldActiveFile doc else ldRoot doc
              workDir = if isDir then ldRoot doc else takeDirectory (ldRoot doc)
              sidecarTarget =
                if inRepo
                  then sidecarPathFor fisherHome (ldRoot doc) True
                  else sidecarPathFor fisherHome activeAbs False
              batches = if null targetBlocks then [[]] else chunksOf 20 targetBlocks
          eBatches <- runBatches fisherHome workDir (ldActiveFile doc) batches
          case eBatches of
            Left err -> pure (Left err)
            Right (mAbs, parsedBlocks) -> do
              now <- getCurrentTime
              (cfg, _) <- loadConfigAt fisherHome
              let nowTxt = T.pack (iso8601Show now)
                  modelTxt = resolveSynthesisModel cfg
                  docHash = docContentHash doc
                  newEntries = buildSidecarEntries nowTxt modelTxt targetBlocks parsedBlocks
                  newAbs =
                    if abstractNeedsSynth
                      then case mAbs of
                        Just absTxt ->
                          Just
                            SidecarAbstract
                              { saFilesSha256 = docHash
                              , saText = absTxt
                              , saGeneratedAt = nowTxt
                              , saModel = modelTxt
                              }
                        Nothing -> Nothing
                      else Nothing
              if M.null newEntries && isNothing newAbs
                then
                  pure
                    ( Left
                        "Synthesis response did not contain any matching declarations or abstract"
                    )
                else do
                  existing <- fromMaybe emptySidecarFile <$> loadSidecar sidecarTarget
                  let merged =
                        SidecarFile
                          { sfVersion = 1
                          , sfDocAbstract = newAbs <|> sfDocAbstract existing
                          , sfBlocks = M.union newEntries (sfBlocks existing)
                          }
                  saveSidecar sidecarTarget merged
                  pure
                    ( Right
                        ( True
                        , "Synthesized "
                            <> T.pack (show (M.size newEntries))
                            <> " declaration(s)"
                            <> (if isJust newAbs then " and module abstract" else "")
                            <> " into "
                            <> T.pack sidecarTarget
                        )
                    )

runBatches
  :: FilePath
  -> FilePath
  -> FilePath
  -> [[LiterateBlock]]
  -> IO (Either Text (Maybe Text, Map Text (Text, Text, Maybe Text)))
runBatches fisherHome workDir activeRel = go Nothing M.empty
  where
    go accAbs accMap [] = pure (Right (accAbs, accMap))
    go accAbs accMap (chunk : rest) = do
      let prompt = buildBatchSynthesisPrompt activeRel chunk
      res <- runHeadlessPrompt fisherHome workDir prompt
      case res of
        Left err -> pure (Left err)
        Right rawResp -> case parseSynthesisResponse rawResp of
          Left err -> pure (Left err)
          Right (mAbs, blockMap) ->
            go (accAbs <|> mAbs) (M.union accMap blockMap) rest

buildSidecarEntries
  :: Text
  -> Text
  -> [LiterateBlock]
  -> Map Text (Text, Text, Maybe Text)
  -> Map Text SidecarEntry
buildSidecarEntries nowTxt modelTxt blocks parsedMap =
  M.fromList (mapMaybe toEntry blocks)
  where
    shortNameCounts =
      M.fromListWith (+) [(lbShortName b, 1 :: Int) | b <- blocks]
    uniqueShort b = M.findWithDefault 0 (lbShortName b) shortNameCounts == 1
    lookupBlock b =
      M.lookup (lbId b) parsedMap
        <|> (if uniqueShort b then M.lookup (lbShortName b) parsedMap else Nothing)
    toEntry b = do
      (eng, spc, prf) <- lookupBlock b
      if T.null (T.strip eng)
        then Nothing
        else
          let spc' = if T.null (T.strip spc) then lbSpec b else spc
           in pure
                ( lbId b
                , SidecarEntry
                    { seSourceSha256 = lbContentHash b
                    , seEnglish = eng
                    , seSpec = spc'
                    , seProofSummary = prf
                    , seGeneratedAt = nowTxt
                    , seModel = modelTxt
                    }
                )

resolveSynthesisModel :: Value -> Text
resolveSynthesisModel cfg =
  fromMaybe "headless-default" $
    cfgText ["fisher", "agent", "model"]
      <|> cfgText ["fisher", "autoformalize", "model"]
      <|> cfgText ["agent", "model"]
      <|> cfgText ["model", "default"]
      <|> cfgText ["model"]
  where
    cfgText p = case getPath p cfg of
      Just (String t) | not (T.null (T.strip t)) -> Just (T.strip t)
      _ -> Nothing

runVerify :: FilePath -> FilePath -> Maybe FilePath -> Bool -> Bool -> IO (Either Text (Bool, Text))
runVerify fisherHome path mFile useParanoid asJson = do
  eDoc <- buildLiterateDoc fisherHome path mFile
  case eDoc of
    Left err -> pure (Left err)
    Right doc -> do
      mParanoidCmd <-
        if useParanoid
          then do
            (cfg, _) <- loadConfigAt fisherHome
            pure $ case getPath ["fisher", "literate", "paranoidCommand"] cfg of
              Just (String t) | not (T.null (T.strip t)) -> Just (T.strip t)
              _ -> Nothing
          else pure Nothing
      let tier = if useParanoid then TierParanoid else TierKernel
      eRes <- verifyLiterateFile mParanoidCmd tier doc
      pure $ case eRes of
        Left err -> Left err
        Right vr ->
          let outTxt =
                if asJson
                  then encodePrettyText vr
                  else renderVerifyReport vr
           in Right (vrPassed vr, outTxt)

renderVerifyReport :: VerifyResult -> Text
renderVerifyReport vr =
  let doc = vrDoc vr
      verdict = if vrPassed vr then "PASSED" else "FAILED"
      header =
        [ "Literate verification (" <> verificationTierText (vrTier vr) <> "): " <> verdict
        , "File: " <> T.pack (ldActiveFile doc)
        ]
          <> ["Command: " <> cmd | Just cmd <- [vrCheckerCommand vr]]
      blockLines =
        ""
          : "Declarations:"
          : [ "  - "
                <> lbId b
                <> " ("
                <> lbKind b
                <> ", L"
                <> T.pack (show (lbStartLine b))
                <> "-"
                <> T.pack (show (lbEndLine b))
                <> "): "
                <> blockStatusText (lbStatus b)
                <> " ["
                <> verificationTierText (lbVerificationTier b)
                <> "]"
                <> if null (lbFlags b)
                     then ""
                     else " flags=[" <> T.intercalate ", " (lbFlags b) <> "]"
            | b <- ldBlocks doc
            ]
      diagLines =
        if null (vrDiagnostics vr)
          then []
          else
            ""
              : "Diagnostics:"
              : [ "  "
                    <> T.pack (deFile d)
                    <> ":"
                    <> T.pack (show (deLine d))
                    <> ":"
                    <> T.pack (show (deCol d))
                    <> ": "
                    <> deSeverity d
                    <> ": "
                    <> deMessage d
                | d <- vrDiagnostics vr
                ]
   in T.unlines (header <> blockLines <> diagLines)

runInitMacros :: FilePath -> IO (Either Text (Bool, Text))
runInitMacros dir = do
  res <- scaffoldLiterateMacros dir
  pure $ case res of
    Left err -> Left err
    Right createdPath ->
      Right
        ( True
        , T.unlines
            [ "Created " <> T.pack createdPath
            , ""
            , "Next steps:"
            , "  1. Import the zero-dependency macro module in your Lean 4 file:"
            , "       import FisherLiterate"
            , "  2. Annotate headline declarations with readable specs in code:"
            , "       literate_spec"
            , "         english := \"Plain-English summary of what this theorem proves.\""
            , "         spec := \"Structured precondition and postcondition.\""
            , "         req := \"REQ-1\""
            , "         headline"
            , "       theorem my_theorem : ... := by ..."
            , "  3. Verify with `fisher literate verify " <> T.pack dir <> " --paranoid` or read the full guide with `fisher literate guide`."
            ]
        )

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs
  | n <= 0 = [xs]
  | otherwise =
      let (hd, tl) = splitAt n xs
       in hd : chunksOf n tl

encodePrettyText :: ToJSON a => a -> Text
encodePrettyText = TE.decodeUtf8 . LBS.toStrict . encodePretty
