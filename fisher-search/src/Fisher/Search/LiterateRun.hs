{-# LANGUAGE MultiWayIf #-}

-- | Replayable verification runner, quote-aware argv tokenizer, unified
-- diff / base-SHA-guarded atomic apply, and headless LLM prompt/synthesis
-- engine for the Literate Proof Reader.
module Fisher.Search.LiterateRun
  ( DiagEntry (..)
  , VerifyResult (..)
  , tokenizeArgv
  , expandTemplate
  , parseLeanDiagnostics
  , verifyLiterateFile
  , computeUnifiedDiff
  , applyStagedFile
  , buildAskPrompt
  , buildBatchSynthesisPrompt
  , parseSynthesisResponse
  , runHeadlessPrompt
  ) where

import Control.Applicative ((<|>))
import Control.Concurrent.Async (concurrently)
import Control.Exception (IOException, try)
import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , Value (..)
  , decodeStrict
  , eitherDecodeStrict
  , object
  , withObject
  , (.:)
  , (.:?)
  , (.!=)
  , (.=)
  )
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isDigit, isSpace)
import Data.Containers.ListUtils (nubOrd)
import Data.Foldable (toList)
import Data.List (stripPrefix)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.IO as TIO
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , executable
  , findExecutable
  , getPermissions
  )
import System.Environment (getEnvironment, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (isAbsolute, makeRelative, normalise, takeDirectory, takeFileName, (</>))
import System.Posix.User (getEffectiveUserID)
import System.Process (CreateProcess (..), StdStream (..), proc, waitForProcess, withCreateProcess)
import Text.Read (readMaybe)

import Fisher.Atomic (atomicWriteFile)
import Fisher.Config (defaultConfig, getPath, loadConfigAt, normalizeMaxTurns)
import Fisher.Py.Difflib (splitLinesKeepEnds, unifiedDiff)
import Fisher.Search.Forensics (FileFlag (..), FileFlagKind (..))
import Fisher.Search.Headless (headlessArgv, nativeBackend)
import Fisher.Search.Index (moduleOf)
import Fisher.Search.Literate
  ( BlockStatus (..)
  , LiterateBlock (..)
  , LiterateDoc (..)
  , VerificationTier (..)
  , blockStatusText
  , verificationTierText
  )
import Fisher.Search.Stream (StreamEvent (..), streamEvents)
import Fisher.Sha256 (sha256Hex)

-- Types ----------------------------------------------------------------

-- | A line-anchored diagnostic parsed from Lean, Lake, or a paranoid checker.
data DiagEntry = DiagEntry
  { deFile :: !FilePath
  , deLine :: !Int
  , deCol :: !Int
  , deSeverity :: !Text
  , deMessage :: !Text
  }
  deriving (Eq, Show)

instance ToJSON DiagEntry where
  toJSON d =
    object
      [ "file" .= deFile d
      , "line" .= deLine d
      , "col" .= deCol d
      , "severity" .= deSeverity d
      , "message" .= deMessage d
      ]

instance FromJSON DiagEntry where
  parseJSON = withObject "DiagEntry" $ \o ->
    DiagEntry
      <$> o .: "file"
      <*> o .: "line"
      <*> o .:? "col" .!= 0
      <*> o .: "severity"
      <*> o .: "message"

-- | Result of replayable verification over a 'LiterateDoc'.
data VerifyResult = VerifyResult
  { vrTier :: !VerificationTier
  , vrCheckerCommand :: !(Maybe Text)
  , vrPassed :: !Bool
  , vrDiagnostics :: ![DiagEntry]
  , vrRawOutput :: !Text
  , vrDoc :: !LiterateDoc
  }
  deriving (Eq, Show)

instance ToJSON VerifyResult where
  toJSON v =
    object
      [ "tier" .= vrTier v
      , "checker_command" .= vrCheckerCommand v
      , "passed" .= vrPassed v
      , "diagnostics" .= vrDiagnostics v
      , "raw_output" .= vrRawOutput v
      , "doc" .= vrDoc v
      ]

-- Argv Tokenizer & Template Expansion ----------------------------------

-- | Quote-aware argv tokenizer handling @'...'@, @"..."@, and @\\@ escapes.
-- Never invokes a shell; shell metacharacters (@;@, @&&@, @$()@) remain
-- literal argv tokens. Rejects unclosed quotes with 'Left'.
tokenizeArgv :: Text -> Either Text [String]
tokenizeArgv = goOutside False [] [] . T.unpack
  where
    flush hasTok cur acc
      | hasTok = reverse cur : acc
      | otherwise = acc

    goOutside hasTok cur acc [] = Right (reverse (flush hasTok cur acc))
    goOutside hasTok cur acc (c : cs)
      | isSpace c = goOutside False [] (flush hasTok cur acc) cs
      | c == '\'' = goSingle cur acc cs
      | c == '"' = goDouble cur acc cs
      | c == '\\' = case cs of
          [] -> Left "Trailing backslash escape in paranoidCommand"
          (x : xs) -> goOutside True (x : cur) acc xs
      | otherwise = goOutside True (c : cur) acc cs

    goSingle _ _ [] = Left "Unclosed quote in paranoidCommand"
    goSingle cur acc ('\'' : cs) = goOutside True cur acc cs
    goSingle cur acc (c : cs) = goSingle (c : cur) acc cs

    goDouble _ _ [] = Left "Unclosed quote in paranoidCommand"
    goDouble cur acc ('"' : cs) = goOutside True cur acc cs
    goDouble cur acc ('\\' : cs) = case cs of
      [] -> Left "Unclosed quote in paranoidCommand"
      (x : xs)
        | x == '"' || x == '\\' -> goDouble (x : cur) acc xs
        | otherwise -> goDouble (x : '\\' : cur) acc xs
    goDouble cur acc (c : cs) = goDouble (c : cur) acc cs

-- | Substitute @{root}@, @{file}@, and @{module}@ inside pre-tokenized
-- argv elements in a single pass without re-splitting spaces.
expandTemplate :: FilePath -> FilePath -> Text -> [String] -> [String]
expandTemplate root file moduleName = map expandTok
  where
    modStr = T.unpack moduleName
    expandTok [] = []
    expandTok s
      | Just rest <- stripPrefix "{root}" s = root <> expandTok rest
      | Just rest <- stripPrefix "{file}" s = file <> expandTok rest
      | Just rest <- stripPrefix "{module}" s = modStr <> expandTok rest
    expandTok (c : cs) = c : expandTok cs

-- Lean Diagnostics Parser ----------------------------------------------

-- | Parse Lean 4 / Lake / paranoid checker output lines of the form
-- @file:line:col: (error|warning|info): message@ (including multi-line
-- continuations and optional Lake leading @info:/warning:/error:@ prefixes).
parseLeanDiagnostics :: Text -> [DiagEntry]
parseLeanDiagnostics raw =
  let cleaned = stripAnsi (T.replace "\r\n" "\n" raw)
      ls = T.splitOn "\n" cleaned
   in reverse (finalize Nothing [] ls)
  where
    finalize cur acc [] = maybe acc (: acc) cur
    finalize cur acc (l : rest)
      | Just d <- parseDiagHeader l =
          let acc' = maybe acc (: acc) cur
           in finalize (Just d) acc' rest
      | otherwise = case cur of
          Nothing -> finalize Nothing acc rest
          Just d
            | isContinuationLine l ->
                let msg' =
                      if T.null (deMessage d)
                        then l
                        else deMessage d <> "\n" <> l
                 in finalize (Just d {deMessage = msg'}) acc rest
            | otherwise ->
                finalize Nothing (d : acc) rest

    isContinuationLine l =
      let s = T.strip l
       in not (T.null s)
            && not (isLakeSummaryLine (T.stripStart l))

    isLakeSummaryLine s =
      any
        (`T.isPrefixOf` s)
        ["error:", "warning:", "info:", "✖", "✔", "build failed", "Some required builds"]

parseDiagHeader :: Text -> Maybe DiagEntry
parseDiagHeader line =
  (stripLakePrefix line >>= parseCore) <|> parseCore line
  where
    stripLakePrefix t =
      T.stripPrefix "info: " t
        <|> T.stripPrefix "warning: " t
        <|> T.stripPrefix "error: " t

    parseCore t =
      let markers =
            [ (": error:", "error")
            , (": warning:", "warning")
            , (": info:", "info")
            ]
          candidates = mapMaybe (\(pat, sev) -> matchMarker pat sev t) markers
       in listToMaybe candidates

    matchMarker pat sev t =
      let (lhs, rhs) = T.breakOn pat t
       in if T.null rhs
            then Nothing
            else do
              (fileTxt, ln, col) <- parseFileLineCol lhs
              let afterSev = T.drop (T.length pat) rhs
                  msg = T.stripStart afterSev
              pure (DiagEntry (T.unpack fileTxt) ln col sev msg)

    parseFileLineCol lhs =
      parseWithCol lhs <|> parseWithoutCol lhs

    parseWithCol lhs = do
      let (beforeCol, colTxt) = T.breakOnEnd ":" lhs
      guardNonEmptyDigits colTxt
      col <- readMaybe (T.unpack colTxt)
      let lhsNoCol = T.dropEnd 1 beforeCol
          (beforeLine, lineTxt) = T.breakOnEnd ":" lhsNoCol
      guardNonEmptyDigits lineTxt
      ln <- readMaybe (T.unpack lineTxt)
      let fileTxt = T.dropEnd 1 beforeLine
      if T.null (T.strip fileTxt)
        then Nothing
        else Just (fileTxt, ln, col)

    parseWithoutCol lhs = do
      let (beforeLine, lineTxt) = T.breakOnEnd ":" lhs
      guardNonEmptyDigits lineTxt
      ln <- readMaybe (T.unpack lineTxt)
      let fileTxt = T.dropEnd 1 beforeLine
      if T.null (T.strip fileTxt)
        then Nothing
        else Just (fileTxt, ln, 0)

    guardNonEmptyDigits txt =
      if not (T.null txt) && T.all isDigit txt then Just () else Nothing

stripAnsi :: Text -> Text
stripAnsi = T.pack . go . T.unpack
  where
    go [] = []
    go ('\ESC' : '[' : rest) = go (dropCsi rest)
    go (c : cs) = c : go cs
    dropCsi [] = []
    dropCsi (c : cs)
      | c >= '@' && c <= '~' = cs
      | otherwise = dropCsi cs

-- Verification Runner --------------------------------------------------

isCriticalFileFlag :: FileFlag -> Bool
isCriticalFileFlag ff = ffKind ff /= FilePrintAxioms

-- | Execute replayable top-to-bottom verification at the requested tier.
-- Never upgrades @TierStatic@ or @TierKernel@ to @StatusParanoidClean@, and
-- returns 'Left' honestly if @TierParanoid@ is requested without an installed
-- or configured paranoid checker.
verifyLiterateFile :: Maybe Text -> VerificationTier -> LiterateDoc -> IO (Either Text VerifyResult)
verifyLiterateFile maybeParanoidCmd tier doc = case tier of
  TierStatic ->
    let blocks' = map downgradeStatic (ldBlocks doc)
        hasUnproved = any (\b -> lbStatus b == StatusUnproved) blocks'
        hasCritFlag = any isCriticalFileFlag (ldFileFlags doc)
        doc' =
          doc
            { ldBlocks = blocks'
            , ldVerificationTier = TierStatic
            , ldCheckerCommand = Nothing
            }
     in pure
          ( Right
              VerifyResult
                { vrTier = TierStatic
                , vrCheckerCommand = Nothing
                , vrPassed = not hasUnproved && not hasCritFlag
                , vrDiagnostics = []
                , vrRawOutput = ""
                , vrDoc = doc'
                }
          )
  TierKernel -> runExternalVerify maybeParanoidCmd TierKernel doc
  TierParanoid -> runExternalVerify maybeParanoidCmd TierParanoid doc
  where
    downgradeStatic b =
      let st' = if lbStatus b == StatusParanoidClean then StatusChecked else lbStatus b
       in b {lbStatus = st', lbVerificationTier = TierStatic}

runExternalVerify :: Maybe Text -> VerificationTier -> LiterateDoc -> IO (Either Text VerifyResult)
runExternalVerify maybeParanoidCmd tier doc
  | ldIsUpload doc =
      pure
        ( Left
            "Cannot run external kernel or paranoid verification directly on an in-memory upload without a file on disk"
        )
  | otherwise = do
      eTarget <- resolveTargetPaths doc
      case eTarget of
        Left err -> pure (Left err)
        Right (rootDir, activeRel, activeAbs, modName, hasLakefile) -> do
          eCmd <- resolveVerifierCmd maybeParanoidCmd tier rootDir activeRel activeAbs modName hasLakefile
          case eCmd of
            Left err -> pure (Left err)
            Right (exePath, args, displayCmd) -> do
              runRes <- runDirectArgv exePath args (Just rootDir) Nothing
              case runRes of
                Left ioErr ->
                  pure
                    ( Left
                        ( "Failed to execute verifier `"
                            <> displayCmd
                            <> "`: "
                            <> T.pack (show ioErr)
                        )
                    )
                Right (exitCode, outTxt, errTxt) -> do
                  let rawOut = combineProcessOutput outTxt errTxt
                      diags = parseLeanDiagnostics rawOut
                      exitOk = exitCode == ExitSuccess
                      hasErrorDiags = any (\d -> deSeverity d == "error") diags
                      hasCritFlag = any isCriticalFileFlag (ldFileFlags doc)
                      checkerPassed = exitOk && not hasErrorDiags && not hasCritFlag
                      blocks' =
                        map
                          (applyDiagsToBlock tier checkerPassed rootDir activeRel activeAbs diags)
                          (ldBlocks doc)
                      anyUnproved = any (\b -> lbStatus b == StatusUnproved) blocks'
                      vrPassed' = checkerPassed && not anyUnproved
                      docTier = if checkerPassed then tier else TierStatic
                      doc' =
                        doc
                          { ldBlocks = blocks'
                          , ldVerificationTier = docTier
                          , ldCheckerCommand = Just displayCmd
                          }
                  pure
                    ( Right
                        VerifyResult
                          { vrTier = tier
                          , vrCheckerCommand = Just displayCmd
                          , vrPassed = vrPassed'
                          , vrDiagnostics = diags
                          , vrRawOutput = rawOut
                          , vrDoc = doc'
                          }
                    )

resolveTargetPaths :: LiterateDoc -> IO (Either Text (FilePath, FilePath, FilePath, Text, Bool))
resolveTargetPaths doc = do
  let rawRoot = ldRoot doc
  isDir <- doesDirectoryExist rawRoot
  if isDir
    then do
      canonRoot <- canonicalizePath rawRoot
      let activeRel = normalise (ldActiveFile doc)
          candidate = canonRoot </> activeRel
      fileExists <- doesFileExist candidate
      if not fileExists
        then pure (Left ("Active Lean file not found on disk: " <> T.pack candidate))
        else do
          canonAbs <- canonicalizePath candidate
          hasLake <- hasLakefileIn canonRoot
          srcDir <- discoverLakeSrcDir canonRoot
          let srcRoot = if null srcDir then canonRoot else canonRoot </> srcDir
              modName = moduleOf srcRoot canonAbs
          pure (Right (canonRoot, makeRelative canonRoot canonAbs, canonAbs, modName, hasLake))
    else do
      isFile <- doesFileExist rawRoot
      if not isFile
        then pure (Left ("Target path does not exist: " <> T.pack rawRoot))
        else do
          canonFile <- canonicalizePath rawRoot
          let parentDir = takeDirectory canonFile
              relFile = takeFileName canonFile
          hasLake <- hasLakefileIn parentDir
          let modName = moduleOf parentDir canonFile
          pure (Right (parentDir, relFile, canonFile, modName, hasLake))

hasLakefileIn :: FilePath -> IO Bool
hasLakefileIn dir = do
  hasToml <- doesFileExist (dir </> "lakefile.toml")
  hasLean <- doesFileExist (dir </> "lakefile.lean")
  pure (hasToml || hasLean)

discoverLakeSrcDir :: FilePath -> IO FilePath
discoverLakeSrcDir root = do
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
      case [ T.strip (T.drop 1 rest)
           | l <- T.lines txt
           , let s = T.strip l
           , "srcDir" `T.isPrefixOf` s
           , let (_, rest) = T.breakOn "=" s
           , not (T.null rest)
           ] of
        (v : _) ->
          let cleaned =
                T.dropWhile (\c -> c == '"' || c == ' ')
                  (T.dropWhileEnd (\c -> c == '"' || c == ' ' || c == ',') v)
           in if T.null cleaned then Nothing else Just (T.unpack cleaned)
        [] -> Nothing

resolveVerifierCmd
  :: Maybe Text
  -> VerificationTier
  -> FilePath
  -> FilePath
  -> FilePath
  -> Text
  -> Bool
  -> IO (Either Text (FilePath, [String], Text))
resolveVerifierCmd maybeParanoidCmd tier rootDir activeRel activeAbs modName hasLakefile =
  case tier of
    TierStatic -> pure (Left "Internal error: TierStatic does not invoke external verifier")
    TierKernel ->
      if hasLakefile
        then do
          mLake <- findExecutable "lake"
          pure $ case mLake of
            Nothing ->
              Left "Lake executable (`lake`) not found on PATH; cannot run kernel verification"
            Just lakeExe ->
              Right (lakeExe, ["env", "lean", activeRel], "lake env lean " <> T.pack activeRel)
        else do
          mLean <- findExecutable "lean"
          pure $ case mLean of
            Nothing ->
              Left "Lean executable (`lean`) not found on PATH; cannot run kernel verification"
            Just leanExe ->
              Right (leanExe, [activeRel], "lean " <> T.pack activeRel)
    TierParanoid ->
      case maybeParanoidCmd >>= nonEmptyText of
        Just rawCmd -> case tokenizeArgv rawCmd of
          Left err -> pure (Left err)
          Right [] -> pure (Left "Empty paranoidCommand")
          Right tokens -> do
            let expanded = expandTemplate rootDir activeAbs modName tokens
            case expanded of
              [] -> pure (Left "Empty paranoidCommand")
              (rawExe : args) -> do
                mExe <- resolveExecutable rawExe
                pure $ case mExe of
                  Nothing ->
                    Left ("Paranoid checker executable not found: " <> T.pack rawExe)
                  Just exePath ->
                    Right (exePath, args, T.unwords (map T.pack (rawExe : args)))
        Nothing -> do
          mComp <- findExecutable "comparator"
          case mComp of
            Just compExe ->
              pure
                ( Right
                    ( compExe
                    , ["--paranoid", activeAbs]
                    , "comparator --paranoid " <> T.pack activeAbs
                    )
                )
            Nothing -> do
              mL4c <- findExecutable "lean4checker"
              case mL4c of
                Nothing ->
                  pure
                    ( Left
                        "No paranoid checker configured or found on PATH (install comparator/lean4checker or set fisher.literate.paranoidCommand)"
                    )
                Just l4cExe ->
                  if hasLakefile
                    then do
                      mLake <- findExecutable "lake"
                      pure $ case mLake of
                        Just lakeExe ->
                          Right
                            ( lakeExe
                            , ["env", "lean4checker", T.unpack modName]
                            , "lake env lean4checker " <> modName
                            )
                        Nothing ->
                          Right
                            ( l4cExe
                            , [T.unpack modName]
                            , "lean4checker " <> modName
                            )
                    else
                      pure
                        ( Right
                            ( l4cExe
                            , [T.unpack modName]
                            , "lean4checker " <> modName
                            )
                        )

resolveExecutable :: FilePath -> IO (Maybe FilePath)
resolveExecutable rawExe
  | '/' `elem` rawExe = do
      isF <- doesFileExist rawExe
      isD <- doesDirectoryExist rawExe
      if isF && not isD
        then do
          perms <- getPermissions rawExe
          pure (if executable perms then Just rawExe else Nothing)
        else pure Nothing
  | otherwise = findExecutable rawExe

applyDiagsToBlock
  :: VerificationTier
  -> Bool
  -> FilePath
  -> FilePath
  -> FilePath
  -> [DiagEntry]
  -> LiterateBlock
  -> LiterateBlock
applyDiagsToBlock tier checkerPassed rootDir activeRel activeAbs diags blk =
  let matching = [d | d <- diags, diagMatchesBlock rootDir activeRel activeAbs blk d]
      hasBlockErr = any (\d -> deSeverity d == "error") matching
      hasBlockSorry = any (\d -> "sorry" `T.isInfixOf` T.toLower (deMessage d)) matching
      errFlags =
        [ "error: " <> T.take 120 (firstLine (deMessage d))
        | d <- matching
        , deSeverity d == "error"
        ]
      sorryFlags = ["sorry" | hasBlockSorry && "sorry" `notElem` lbFlags blk]
      flags' = nubOrd (lbFlags blk <> sorryFlags <> errFlags)
      (status', tier') =
        if
          | hasBlockErr || hasBlockSorry || lbStatus blk == StatusUnproved ->
              (StatusUnproved, TierStatic)
          | lbStatus blk == StatusFlagged ->
              (StatusFlagged, if checkerPassed then tier else TierStatic)
          | lbStatus blk == StatusAgentWorking ->
              (StatusAgentWorking, lbVerificationTier blk)
          | checkerPassed -> case tier of
              TierParanoid -> (StatusParanoidClean, TierParanoid)
              TierKernel -> (StatusChecked, TierKernel)
              TierStatic -> (StatusChecked, TierStatic)
          | otherwise ->
              (StatusChecked, TierStatic)
   in blk
        { lbStatus = status'
        , lbVerificationTier = tier'
        , lbFlags = flags'
        }
  where
    firstLine t = fromMaybe t (listToMaybe (T.splitOn "\n" t))

diagMatchesBlock :: FilePath -> FilePath -> FilePath -> LiterateBlock -> DiagEntry -> Bool
diagMatchesBlock rootDir activeRel activeAbs blk d =
  diagMatchesActiveFile rootDir activeRel activeAbs (deFile d)
    && deLine d >= lbStartLine blk
    && deLine d <= lbEndLine blk

diagMatchesActiveFile :: FilePath -> FilePath -> FilePath -> FilePath -> Bool
diagMatchesActiveFile rootDir activeRel activeAbs diagFile =
  let relNorm = stripDotSlash (normalise activeRel)
      absNorm = normalise activeAbs
      diagNorm = stripDotSlash (normalise diagFile)
   in if isAbsolute diagFile
        then
          normalise diagFile == absNorm
            || stripDotSlash (normalise (makeRelative rootDir (normalise diagFile))) == relNorm
        else diagNorm == relNorm
  where
    stripDotSlash p = case p of
      '.' : '/' : rest -> stripDotSlash rest
      other -> other

combineProcessOutput :: Text -> Text -> Text
combineProcessOutput outTxt errTxt =
  case (T.null (T.strip outTxt), T.null (T.strip errTxt)) of
    (True, True) -> ""
    (False, True) -> outTxt
    (True, False) -> errTxt
    (False, False) -> T.stripEnd outTxt <> "\n" <> errTxt

-- Unified Diff & Base-SHA-Guarded Apply --------------------------------

-- | Compute a unified diff with @--- a/<rel>@ / @+++ b/<rel>@ headers and
-- 3 lines of context; returns @""@ when texts are identical.
computeUnifiedDiff :: FilePath -> Text -> Text -> Text
computeUnifiedDiff relPath oldText newText
  | oldText == newText = ""
  | otherwise =
      let ensureNl xs = [if "\n" `T.isSuffixOf` l then l else l <> "\n" | l <- xs]
          a = ensureNl (splitLinesKeepEnds oldText)
          b = ensureNl (splitLinesKeepEnds newText)
          p = T.pack relPath
          d = unifiedDiff a b ("a/" <> p) ("b/" <> p)
       in if T.null d
            then "--- a/" <> p <> "\n+++ b/" <> p <> "\n"
            else d

-- | Atomically write @newContent@ to @targetPath@ only if the on-disk file's
-- SHA-256 hex digest still matches @expectedBaseSha@. Refuses modified files
-- with 'Left' without touching disk.
applyStagedFile :: FilePath -> Text -> Text -> IO (Either Text ())
applyStagedFile targetPath expectedBaseSha newContent = do
  readRes <- try (BS.readFile targetPath) :: IO (Either IOException BS.ByteString)
  case readRes of
    Left ioErr ->
      pure
        ( Left
            ( "Could not read target file "
                <> T.pack targetPath
                <> ": "
                <> T.pack (show ioErr)
            )
        )
    Right currentBytes ->
      let currentSha = sha256Hex currentBytes
          expectedNorm = T.toLower (T.strip expectedBaseSha)
       in if currentSha /= expectedNorm
            then
              pure
                ( Left
                    ( "Target file "
                        <> T.pack targetPath
                        <> " was modified on disk since the change was staged (expected SHA-256 "
                        <> expectedNorm
                        <> ", found "
                        <> currentSha
                        <> ")"
                    )
                )
            else do
              writeRes <-
                try (atomicWriteFile ".fisher-apply.tmp" targetPath (TE.encodeUtf8 newContent))
                  :: IO (Either IOException ())
              pure $ case writeRes of
                Left ioErr ->
                  Left ("Failed to atomically apply staged change: " <> T.pack (show ioErr))
                Right () -> Right ()

-- Prompt Builders & Synthesis Parser -----------------------------------

-- | Build a grounded prompt for a user question about a single 'LiterateBlock'.
buildAskPrompt :: LiterateBlock -> Text -> Text
buildAskPrompt blk question =
  T.unlines $
    [ "You are explaining a Lean 4 declaration in Theorem Fisher's Literate Proof Reader."
    , "Answer concisely, clearly, and accurately, grounded ONLY in the Lean source code,"
    , "existing specification/docstring, flags, and trust-cone summary below."
    , "Never claim an unproved (`sorry` or axiom) declaration is proved, and never invent proof steps."
    , ""
    , "Declaration: " <> lbId blk <> " (" <> lbKind blk <> ")"
    , "Location: " <> T.pack (lbFile blk) <> ":" <> showT (lbStartLine blk) <> "-" <> showT (lbEndLine blk)
    , "Status: " <> blockStatusText (lbStatus blk) <> " (tier: " <> verificationTierText (lbVerificationTier blk) <> ")"
    , "Trust summary: " <> lbTrustSummary blk
    ]
      <> ["Flags: " <> T.intercalate ", " (lbFlags blk) | not (null (lbFlags blk))]
      <> ["Requirements: " <> T.intercalate ", " (lbRequirementIds blk) | not (null (lbRequirementIds blk))]
      <> ["Current English summary: " <> lbEnglish blk | not (T.null (T.strip (lbEnglish blk)))]
      <> ["Current readable spec: " <> lbSpec blk | not (T.null (T.strip (lbSpec blk)))]
      <> ["Proof summary: " <> p | Just p <- [lbProofSummary blk], not (T.null (T.strip p))]
      <> [ ""
         , "Lean source:"
         , "```lean"
         , lbLean blk
         , "```"
         , ""
         , "Question: " <> question
         ]

-- | Build a single batched JSON synthesis prompt for all declarations in a file.
buildBatchSynthesisPrompt :: FilePath -> [LiterateBlock] -> Text
buildBatchSynthesisPrompt relFile blocks =
  T.unlines $
    [ "Synthesize human-readable literate documentation for the Lean 4 file `" <> T.pack relFile <> "`."
    , "Ground every summary strictly in each declaration's actual Lean code, docstring, and trust summary."
    , "If a declaration uses `sorry` or `axiom`, state honestly that it is unproved or postulated."
    , ""
    , "Return ONLY a single valid JSON object (no surrounding prose) with this exact schema:"
    , "{"
    , "  \"abstract\": \"1-3 sentence module overview\","
    , "  \"blocks\": {"
    , "    \"<exact_block_id>\": {"
    , "      \"english\": \"Plain-English explanation of what this declaration states or defines.\","
    , "      \"spec\": \"Structured readable specification (inputs, preconditions, postconditions/property).\","
    , "      \"proof_summary\": \"Concise 1-2 sentence proof idea, or null for definitions/unproved declarations.\""
    , "    }"
    , "  }"
    , "}"
    , ""
    , "Declarations to summarize:"
    ]
      <> concatMap formatBlock blocks
  where
    formatBlock b =
      [ ""
      , "---"
      , "block_id: " <> lbId b
      , "kind: " <> lbKind b
      , "status: " <> blockStatusText (lbStatus b)
      , "trust_summary: " <> lbTrustSummary b
      ]
        <> ["flags: " <> T.intercalate ", " (lbFlags b) | not (null (lbFlags b))]
        <> ["requirements: " <> T.intercalate ", " (lbRequirementIds b) | not (null (lbRequirementIds b))]
        <> [ "existing_english: " <> lbEnglish b
           , "lean:"
           , "```lean"
           , lbLean b
           , "```"
           ]

-- | Parse the JSON synthesis response into @(maybeAbstract, Map blockId (english, spec, proofSummary))@,
-- tolerating markdown code fences and surrounding commentary.
parseSynthesisResponse :: Text -> Either Text (Maybe Text, Map Text (Text, Text, Maybe Text))
parseSynthesisResponse raw = do
  val <- extractJsonValue raw
  case val of
    Object obj -> do
      let mAbs =
            (lookupOptText "abstract" obj <|> lookupOptText "doc_abstract" obj)
              >>= nonEmptyText
      case KM.lookup "blocks" obj of
        Just (Object blocksObj) -> do
          pairs <- traverse parseBlockPair (KM.toList blocksObj)
          pure (mAbs, M.fromList pairs)
        Just (Array arr) -> do
          pairs <- traverse parseBlockObj (toList arr)
          pure (mAbs, M.fromList pairs)
        Just _ -> Left "Synthesis JSON field 'blocks' must be an object or array"
        Nothing ->
          case mAbs of
            Just _ -> pure (mAbs, M.empty)
            Nothing -> Left "Synthesis JSON missing 'blocks' object"
    _ -> Left "Synthesis response JSON must be a JSON object"
  where
    parseBlockPair (k, v) = case v of
      Object bo -> do
        entry <- parseEntryFields bo
        pure (K.toText k, entry)
      _ -> Left ("Synthesis entry for `" <> K.toText k <> "` must be a JSON object")

    parseBlockObj = \case
      Object bo -> do
        bid <- case lookupOptText "id" bo <|> lookupOptText "block_id" bo of
          Just t | not (T.null (T.strip t)) -> Right (T.strip t)
          _ -> Left "Synthesis array element missing 'id' / 'block_id'"
        entry <- parseEntryFields bo
        pure (bid, entry)
      _ -> Left "Synthesis array element must be a JSON object"

    parseEntryFields bo = do
      eng <- case KM.lookup "english" bo of
        Just (String t) -> Right (T.strip t)
        _ -> Left "Synthesis block entry missing string field 'english'"
      let spc = fromMaybe "" (lookupOptText "spec" bo)
          prf = lookupOptText "proof_summary" bo >>= nonEmptyText
      pure (eng, T.strip spc, prf)

    lookupOptText k o = case KM.lookup (K.fromText k) o of
      Just (String t) -> Just t
      _ -> Nothing

extractJsonValue :: Text -> Either Text Value
extractJsonValue raw =
  let stripped = T.strip raw
      fencedCandidates = extractFencedBlocks stripped
      objectCandidates = extractBalancedJsonObjects stripped
      candidates = stripped : fencedCandidates <> objectCandidates
   in case listToMaybe (mapMaybe decodeCand candidates) of
        Just v -> Right v
        Nothing -> Left "Could not extract valid JSON from synthesis response"
  where
    decodeCand t =
      if T.null (T.strip t)
        then Nothing
        else either (const Nothing) Just (eitherDecodeStrict (TE.encodeUtf8 t))

extractFencedBlocks :: Text -> [Text]
extractFencedBlocks txt = go Nothing [] (T.lines (T.replace "\r\n" "\n" txt))
  where
    go Nothing acc [] = reverse acc
    go (Just buf) acc [] = reverse (T.unlines (reverse buf) : acc)
    go Nothing acc (l : ls)
      | "```" `T.isPrefixOf` T.stripStart l = go (Just []) acc ls
      | otherwise = go Nothing acc ls
    go (Just buf) acc (l : ls)
      | "```" `T.isPrefixOf` T.stripStart l =
          go Nothing (T.unlines (reverse buf) : acc) ls
      | otherwise = go (Just (l : buf)) acc ls

extractBalancedJsonObjects :: Text -> [Text]
extractBalancedJsonObjects = goOutside [] . T.unpack
  where
    goOutside acc [] = reverse acc
    goOutside acc ('{' : cs) =
      case takeBalanced 1 False False ['{'] cs of
        Just (objStr, rest) -> goOutside (T.pack objStr : acc) rest
        Nothing -> reverse acc
    goOutside acc (_ : cs) = goOutside acc cs

    takeBalanced :: Int -> Bool -> Bool -> String -> String -> Maybe (String, String)
    takeBalanced 0 _ _ buf rest = Just (reverse buf, rest)
    takeBalanced _ _ _ _ [] = Nothing
    takeBalanced depth inStr esc buf (c : cs)
      | esc = takeBalanced depth inStr False (c : buf) cs
      | inStr && c == '\\' = takeBalanced depth True True (c : buf) cs
      | inStr && c == '"' = takeBalanced depth False False (c : buf) cs
      | inStr = takeBalanced depth True False (c : buf) cs
      | c == '"' = takeBalanced depth True False (c : buf) cs
      | c == '{' = takeBalanced (depth + 1) False False (c : buf) cs
      | c == '}' =
          let d' = depth - 1
           in takeBalanced d' False False (c : buf) cs
      | otherwise = takeBalanced depth False False (c : buf) cs

-- Headless LLM Execution -----------------------------------------------

-- | Invoke the configured headless backend (@fisher.workflow.backend@ /
-- @fisher.autoformalize.backend@ and @fisher.agent.model@ /
-- @fisher.autoformalize.model@ via 'loadConfigAt') with 'headlessArgv' and
-- direct process execution (never via a shell), returning the final assistant
-- text from @stream-json@ or plain output.
runHeadlessPrompt :: FilePath -> FilePath -> Text -> IO (Either Text Text)
runHeadlessPrompt fisherHome workDir prompt = do
  dirOk <- if null workDir then pure True else doesDirectoryExist workDir
  if not dirOk
    then pure (Left ("Working directory does not exist: " <> T.pack workDir))
    else do
      (cfg, _) <-
        if null fisherHome
          then pure (normalizeMaxTurns defaultConfig, [])
          else loadConfigAt fisherHome
      envBackend <- lookupEnv "FISHER_AUTOFORMALIZE_BACKEND"
      let rawBackend = resolveBackendName cfg envBackend
          mModel = resolveModelName cfg
      eLaunch <- buildHeadlessLaunch rawBackend mModel prompt
      case eLaunch of
        Left err -> pure (Left err)
        Right (exePath, args) -> do
          env0 <- getEnvironment
          let childEnv =
                if null fisherHome
                  then env0
                  else ("FISHER_HOME", fisherHome) : filter ((/= "FISHER_HOME") . fst) env0
              mCwd = if null workDir then Nothing else Just workDir
          runRes <- runDirectArgv exePath args mCwd (Just childEnv)
          pure $ case runRes of
            Left ioErr ->
              Left
                ( "Failed to invoke headless backend `"
                    <> rawBackend
                    <> "`: "
                    <> T.pack (show ioErr)
                )
            Right (exitCode, outTxt, errTxt) ->
              extractHeadlessResponse rawBackend exitCode outTxt errTxt

resolveBackendName :: Value -> Maybe String -> Text
resolveBackendName cfg mEnv =
  let raw =
        fromMaybe "claude-code" $
          (mEnv >>= nonEmptyText . T.pack)
            <|> cfgText ["fisher", "workflow", "backend"]
            <|> cfgText ["fisher", "autoformalize", "backend"]
      norm = T.replace "/" "-" (T.replace "_" "-" (T.toLower (T.strip raw)))
   in case norm of
        "claude" -> "claude-code"
        "claude-code" -> "claude-code"
        "codex" -> "codex"
        "codex-cli" -> "codex"
        "openai-codex" -> "codex"
        "native" -> nativeBackend
        "fisher" -> nativeBackend
        "antigravity" -> "antigravity"
        "agy" -> "antigravity"
        "opencode" -> "opencode"
        "open-code" -> "opencode"
        other -> other
  where
    cfgText p = case getPath p cfg of
      Just (String t) -> nonEmptyText t
      _ -> Nothing

resolveModelName :: Value -> Maybe Text
resolveModelName cfg =
  cfgText ["fisher", "agent", "model"]
    <|> cfgText ["fisher", "autoformalize", "model"]
    <|> cfgText ["agent", "model"]
  where
    cfgText p = case getPath p cfg of
      Just (String t) -> nonEmptyText t
      _ -> Nothing

buildHeadlessLaunch :: Text -> Maybe Text -> Text -> IO (Either Text (FilePath, [String]))
buildHeadlessLaunch backend mModel prompt =
  case backendExeName backend of
    Nothing ->
      pure (either Left (const (Left ("no headless form for backend " <> backend))) (headlessArgv backend [backend, prompt] "" 12))
    Just exeName -> do
      mExe <- findBackendExe backend exeName
      case mExe of
        Nothing ->
          pure
            ( Left
                ( "Headless backend `"
                    <> backend
                    <> "` executable (`"
                    <> T.pack exeName
                    <> "`) not found on PATH"
                )
            )
        Just exePath -> do
          baseArgv <- buildBaseArgv exePath
          pure $ case headlessArgv backend baseArgv "" 12 of
            Left err -> Left err
            Right [] -> Left "Headless backend produced empty argv"
            Right (exeTok : restToks) -> Right (T.unpack exeTok, map T.unpack restToks)
  where
    backendExeName = \case
      "claude-code" -> Just "claude"
      b | b == nativeBackend -> Just "fisher"
      "codex" -> Just "codex"
      "antigravity" -> Just "agy"
      "opencode" -> Just "opencode"
      _ -> Nothing

    findBackendExe b exeName = do
      found <- findExecutable exeName
      case found of
        Just p -> pure (Just p)
        Nothing
          | b == nativeBackend -> do
              self <- getExecutablePath
              pure (if takeFileName self == "fisher" then Just self else Nothing)
          | otherwise -> pure Nothing

    modelFlags flag = maybe [] (\m -> [flag, m]) mModel

    buildBaseArgv exePath = case backend of
      "claude-code" -> do
        uid <- getEffectiveUserID
        let permFlags =
              if uid == 0
                then ["--permission-mode", "bypassPermissions"]
                else ["--dangerously-skip-permissions"]
        pure ([T.pack exePath] <> modelFlags "--model" <> permFlags <> [prompt])
      b | b == nativeBackend ->
        pure ([T.pack exePath, "chat"] <> modelFlags "-m" <> ["-q", prompt])
      "codex" ->
        pure ([T.pack exePath] <> modelFlags "--model" <> ["--dangerously-bypass-approvals-and-sandbox", prompt])
      "antigravity" ->
        pure ([T.pack exePath] <> modelFlags "--model" <> ["--dangerously-skip-permissions", "-i", prompt])
      "opencode" ->
        pure ([T.pack exePath] <> modelFlags "--model" <> ["--prompt", prompt])
      _ ->
        pure [T.pack exePath, prompt]

extractHeadlessResponse :: Text -> ExitCode -> Text -> Text -> Either Text Text
extractHeadlessResponse backend exitCode outTxt errTxt =
  let outBytes = TE.encodeUtf8 outTxt
      objs = [o | l <- BC.lines outBytes, Just (Object o) <- [decodeStrict l]]
      results = [o | o <- objs, strField "type" o == Just "result"]
      streamMsgs =
        [ t
        | e <- streamEvents backend outBytes
        , stKind e == "message"
        , Object o <- [stData e]
        , Just (String t) <- [KM.lookup "text" o]
        , not (T.null (T.strip t))
        ]
      opencodeMsgs =
        if backend == "opencode"
          then mapMaybe extractOpencodeText objs
          else []
   in case reverse results of
        (r : _) ->
          let isErr =
                KM.lookup "is_error" r == Just (Bool True)
                  || maybe False ("error" `T.isPrefixOf`) (strField "subtype" r)
           in if isErr
                then Left (pickErrorDetail r objs)
                else case (exitCode, nonEmptyText =<< strField "result" r) of
                  (ExitSuccess, Just resTxt) -> Right resTxt
                  (ExitSuccess, Nothing) ->
                    case listToMaybe (reverse streamMsgs) of
                      Just m -> Right m
                      Nothing -> Left ("Headless backend `" <> backend <> "` returned empty result")
                  (ExitFailure c, _) ->
                    Left (formatExitErr c (pickErrorDetail r objs))
        [] ->
          case exitCode of
            ExitSuccess ->
              case listToMaybe (reverse (streamMsgs <> opencodeMsgs)) <|> nonEmptyText outTxt of
                Just txt -> Right txt
                Nothing -> Left ("Headless backend `" <> backend <> "` exited 0 with empty output")
            ExitFailure c ->
              let streamErr = listToMaybe (reverse (mapMaybe extractStreamError objs))
                  detail = fromMaybe (firstNonEmpty [errTxt, outTxt]) streamErr
               in Left (formatExitErr c detail)
  where
    strField k o = case KM.lookup (K.fromText k) o of
      Just (String s) -> Just s
      _ -> Nothing

    extractOpencodeText o =
      case strField "type" o of
        Just "text" ->
          (case KM.lookup "part" o of Just (Object p) -> strField "text" p; _ -> Nothing)
            <|> strField "text" o
            >>= nonEmptyText
        Just "message" ->
          (strField "content" o <|> strField "text" o) >>= nonEmptyText
        _ -> Nothing

    extractStreamError o = case strField "type" o of
      Just "error" -> strField "message" o >>= nonEmptyText
      Just "turn.failed" -> case KM.lookup "error" o of
        Just (Object e) -> strField "message" e >>= nonEmptyText
        _ -> Nothing
      _ -> Nothing

    pickErrorDetail r objs =
      fromMaybe
        (firstNonEmpty [errTxt, outTxt])
        ( (strField "error" r >>= nonEmptyText)
            <|> (strField "result" r >>= nonEmptyText)
            <|> listToMaybe (reverse (mapMaybe extractStreamError objs))
        )

    firstNonEmpty xs =
      fromMaybe "" (listToMaybe (mapMaybe nonEmptyText xs))

    formatExitErr c detail =
      "Headless backend `"
        <> backend
        <> "` failed (exit "
        <> showT c
        <> ")"
        <> if T.null (T.strip detail) then "" else ": " <> T.strip detail

-- Small Helpers --------------------------------------------------------

-- | Invoke an external command directly via @proc@ (never via @/bin/sh@ or
-- @shell@), reading stdout and stderr concurrently as UTF-8.
runDirectArgv
  :: FilePath
  -> [String]
  -> Maybe FilePath
  -> Maybe [(String, String)]
  -> IO (Either IOException (ExitCode, Text, Text))
runDirectArgv exe args mCwd mEnv = try $ do
  let cp =
        (proc exe args)
          { cwd = mCwd
          , env = mEnv
          , std_in = NoStream
          , std_out = CreatePipe
          , std_err = CreatePipe
          }
  withCreateProcess cp $ \_ mOut mErr ph -> do
    let readH = maybe (pure BS.empty) BS.hGetContents
    ((outBs, errBs), code) <- concurrently (concurrently (readH mOut) (readH mErr)) (waitForProcess ph)
    pure
      ( code
      , TE.decodeUtf8With TEE.lenientDecode outBs
      , TE.decodeUtf8With TEE.lenientDecode errBs
      )

nonEmptyText :: Text -> Maybe Text
nonEmptyText t =
  let s = T.strip t
   in if T.null s then Nothing else Just s

showT :: (Show a) => a -> Text
showT = T.pack . show
