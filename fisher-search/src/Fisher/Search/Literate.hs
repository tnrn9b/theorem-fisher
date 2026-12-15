{-# LANGUAGE MultiWayIf #-}

-- | Core declaration-anchored Literate Proof Reader IR, in-source doc-spec
-- and Approach 2 macro (@literate_spec@) parser, hash-locked sidecar prose
-- cache, two-axis (@Granularity@ x @Prosaicness@) text projector, and
-- zero-dependency Lean 4 macro scaffold.
module Fisher.Search.Literate
  ( -- * Status, tier, prose provenance & role enums
    BlockStatus (..)
  , blockStatusText
  , parseBlockStatus
  , VerificationTier (..)
  , verificationTierText
  , parseVerificationTier
  , ProseSource (..)
  , proseSourceText
  , parseProseSource
  , BlockRole (..)
  , blockRoleText
  , parseBlockRole
    -- * Core IR types
  , StagedChange (..)
  , LiterateBlock (..)
  , LiterateDoc (..)
  , ParsedDocSpec (..)
    -- * Sidecar cache types & operations
  , SidecarAbstract (..)
  , SidecarEntry (..)
  , SidecarFile (..)
  , emptySidecarFile
  , docContentHash
  , sidecarPathFor
  , loadSidecar
  , saveSidecar
  , applySidecar
  , structuralSpecFallback
  , buildSidecarEntries
    -- * Parsing, building & projection
  , parseDocSpec
  , buildLiterateDoc
  , buildLiterateDocFromFiles
  , projectLiterateText
    -- * Approach 2 macro scaffold & guide
  , fisherLiterateMacroSource
  , literateAuthoringGuide
  , scaffoldLiterateMacros
  ) where

import Control.Applicative ((<|>))
import Control.Exception (IOException, try)
import Data.Aeson
  ( FromJSON (..)
  , ToJSON (..)
  , Value (..)
  , eitherDecodeStrict
  , encode
  , object
  , withObject
  , withText
  , (.!=)
  , (.:)
  , (.:?)
  , (.=)
  )
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as LBS
import Data.Char (isAlphaNum, isSpace, toUpper)
import Data.Containers.ListUtils (nubOrd)
import Data.List (find, sort, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Vector as V
import System.Directory
  ( canonicalizePath
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , listDirectory
  , pathIsSymbolicLink
  )
import System.FilePath
  ( makeRelative
  , normalise
  , takeDirectory
  , takeExtension
  , takeFileName
  , (</>)
  )

import Fisher.Atomic (atomicWriteFile)
import Fisher.Search.Forensics
  ( FileFlag (..)
  , ForensicsGraph (..)
  , ForensicsNode (..)
  , NodeFlag (..)
  , TrustCone (..)
  , analyzeFiles
  , analyzePath
  , computeTrustCone
  , flagText
  )
import Fisher.Search.Index (Kind (..), kindText, maskSource, moduleOf, statementEnd)
import Fisher.Sha256 (sha256Hex)

-- Enums ----------------------------------------------------------------

-- | Verification and workflow state of a single declaration block.
data BlockStatus
  = StatusParanoidClean
  | StatusChecked
  | StatusAgentWorking
  | StatusFlagged
  | StatusUnproved
  deriving (Eq, Ord, Show, Enum, Bounded)

blockStatusText :: BlockStatus -> Text
blockStatusText = \case
  StatusParanoidClean -> "paranoid_clean"
  StatusChecked -> "checked"
  StatusAgentWorking -> "agent_working"
  StatusFlagged -> "flagged"
  StatusUnproved -> "unproved"

parseBlockStatus :: Text -> Either Text BlockStatus
parseBlockStatus raw = case T.toLower (T.strip raw) of
  "paranoid_clean" -> Right StatusParanoidClean
  "checked" -> Right StatusChecked
  "agent_working" -> Right StatusAgentWorking
  "flagged" -> Right StatusFlagged
  "unproved" -> Right StatusUnproved
  other -> Left ("Unknown BlockStatus: " <> other)

instance ToJSON BlockStatus where
  toJSON = String . blockStatusText
  toEncoding = toEncoding . blockStatusText

instance FromJSON BlockStatus where
  parseJSON = withText "BlockStatus" $ either (fail . T.unpack) pure . parseBlockStatus

-- | Highest verification tier completed for a document or block.
data VerificationTier
  = TierStatic
  | TierKernel
  | TierParanoid
  deriving (Eq, Ord, Show, Enum, Bounded)

verificationTierText :: VerificationTier -> Text
verificationTierText = \case
  TierStatic -> "static"
  TierKernel -> "kernel"
  TierParanoid -> "paranoid"

parseVerificationTier :: Text -> Either Text VerificationTier
parseVerificationTier raw = case T.toLower (T.strip raw) of
  "static" -> Right TierStatic
  "kernel" -> Right TierKernel
  "paranoid" -> Right TierParanoid
  other -> Left ("Unknown VerificationTier: " <> other)

instance ToJSON VerificationTier where
  toJSON = String . verificationTierText
  toEncoding = toEncoding . verificationTierText

instance FromJSON VerificationTier where
  parseJSON = withText "VerificationTier" $ either (fail . T.unpack) pure . parseVerificationTier

-- | Provenance and staleness of the natural-language/spec prose layer.
data ProseSource
  = ProseInSource
  | ProseSidecarFresh
  | ProseSidecarStale
  | ProseFallback
  deriving (Eq, Ord, Show, Enum, Bounded)

proseSourceText :: ProseSource -> Text
proseSourceText = \case
  ProseInSource -> "in_source"
  ProseSidecarFresh -> "sidecar_fresh"
  ProseSidecarStale -> "sidecar_stale"
  ProseFallback -> "fallback"

parseProseSource :: Text -> Either Text ProseSource
parseProseSource raw = case T.toLower (T.strip raw) of
  "in_source" -> Right ProseInSource
  "sidecar_fresh" -> Right ProseSidecarFresh
  "sidecar_stale" -> Right ProseSidecarStale
  "fallback" -> Right ProseFallback
  other -> Left ("Unknown ProseSource: " <> other)

instance ToJSON ProseSource where
  toJSON = String . proseSourceText
  toEncoding = toEncoding . proseSourceText

instance FromJSON ProseSource where
  parseJSON = withText "ProseSource" $ either (fail . T.unpack) pure . parseProseSource

-- | Granularity role determining when a block unfolds in Outline vs Full view.
data BlockRole
  = RoleHeadline
  | RoleDetail
  deriving (Eq, Ord, Show, Enum, Bounded)

blockRoleText :: BlockRole -> Text
blockRoleText = \case
  RoleHeadline -> "headline"
  RoleDetail -> "detail"

parseBlockRole :: Text -> Either Text BlockRole
parseBlockRole raw = case T.toLower (T.strip raw) of
  "headline" -> Right RoleHeadline
  "detail" -> Right RoleDetail
  other -> Left ("Unknown BlockRole: " <> other)

instance ToJSON BlockRole where
  toJSON = String . blockRoleText
  toEncoding = toEncoding . blockRoleText

instance FromJSON BlockRole where
  parseJSON = withText "BlockRole" $ either (fail . T.unpack) pure . parseBlockRole

-- Core IR --------------------------------------------------------------

-- | A background agent modification staged on an isolated copy awaiting Apply.
data StagedChange = StagedChange
  { scChangeId :: !Text
  , scBlockId :: !Text
  , scTaskId :: !Text
  , scRunId :: !(Maybe Text)
  , scState :: !Text
  , scUnifiedDiff :: !Text
  , scVerifiedTier :: !(Maybe VerificationTier)
  , scVerifyPassed :: !(Maybe Bool)
  , scError :: !(Maybe Text)
  }
  deriving (Eq, Show)

instance ToJSON StagedChange where
  toJSON sc =
    object
      [ "change_id" .= scChangeId sc
      , "block_id" .= scBlockId sc
      , "task_id" .= scTaskId sc
      , "run_id" .= scRunId sc
      , "state" .= scState sc
      , "unified_diff" .= scUnifiedDiff sc
      , "verified_tier" .= scVerifiedTier sc
      , "verify_passed" .= scVerifyPassed sc
      , "error" .= scError sc
      ]

instance FromJSON StagedChange where
  parseJSON = withObject "StagedChange" $ \o ->
    StagedChange
      <$> o .: "change_id"
      <*> o .: "block_id"
      <*> o .: "task_id"
      <*> o .:? "run_id"
      <*> o .: "state"
      <*> o .: "unified_diff"
      <*> o .:? "verified_tier"
      <*> o .:? "verify_passed"
      <*> o .:? "error"

-- | One Lean declaration anchored to exact lines and content SHA-256.
data LiterateBlock = LiterateBlock
  { lbId :: !Text
  , lbShortName :: !Text
  , lbNamespace :: !Text
  , lbKind :: !Text
  , lbFile :: !FilePath
  , lbStartLine :: !Int
  , lbEndLine :: !Int
  , lbRole :: !BlockRole
  , lbContentHash :: !Text
  , lbRequirementIds :: ![Text]
  , lbEnglish :: !Text
  , lbSpec :: !Text
  , lbLean :: !Text
  , lbProofSummary :: !(Maybe Text)
  , lbProseSource :: !ProseSource
  , lbStatus :: !BlockStatus
  , lbVerificationTier :: !VerificationTier
  , lbActiveAgent :: !(Maybe Text)
  , lbStagedChange :: !(Maybe StagedChange)
  , lbFlags :: ![Text]
  , lbTrustSummary :: !Text
  }
  deriving (Eq, Show)

instance ToJSON LiterateBlock where
  toJSON b =
    object
      [ "id" .= lbId b
      , "short_name" .= lbShortName b
      , "namespace" .= lbNamespace b
      , "kind" .= lbKind b
      , "file" .= lbFile b
      , "start_line" .= lbStartLine b
      , "end_line" .= lbEndLine b
      , "role" .= lbRole b
      , "content_hash" .= lbContentHash b
      , "requirement_ids" .= lbRequirementIds b
      , "english" .= lbEnglish b
      , "spec" .= lbSpec b
      , "lean" .= lbLean b
      , "proof_summary" .= lbProofSummary b
      , "prose_source" .= lbProseSource b
      , "status" .= lbStatus b
      , "verification_tier" .= lbVerificationTier b
      , "active_agent" .= lbActiveAgent b
      , "staged_change" .= lbStagedChange b
      , "flags" .= lbFlags b
      , "trust_summary" .= lbTrustSummary b
      ]

-- | Top-level literate representation of an active Lean file in a project.
data LiterateDoc = LiterateDoc
  { ldRoot :: !FilePath
  , ldActiveFile :: !FilePath
  , ldProjectFiles :: ![FilePath]
  , ldTitle :: !Text
  , ldAbstract :: !Text
  , ldAbstractSource :: !ProseSource
  , ldBlocks :: ![LiterateBlock]
  , ldFileFlags :: ![FileFlag]
  , ldHasMacroSupport :: !Bool
  , ldVerificationTier :: !VerificationTier
  , ldCheckerCommand :: !(Maybe Text)
  , ldIsUpload :: !Bool
  }
  deriving (Eq, Show)

instance ToJSON LiterateDoc where
  toJSON d =
    object
      [ "root" .= ldRoot d
      , "active_file" .= ldActiveFile d
      , "project_files" .= ldProjectFiles d
      , "title" .= ldTitle d
      , "abstract" .= ldAbstract d
      , "abstract_source" .= ldAbstractSource d
      , "blocks" .= ldBlocks d
      , "file_flags" .= ldFileFlags d
      , "has_macro_support" .= ldHasMacroSupport d
      , "verification_tier" .= ldVerificationTier d
      , "checker_command" .= ldCheckerCommand d
      , "is_upload" .= ldIsUpload d
      ]

-- | Structured tags extracted from a @\/-- ... -\/@ or @\/-! ... -\/@ comment.
data ParsedDocSpec = ParsedDocSpec
  { pdsAbstract :: !(Maybe Text)
  , pdsEnglish :: !(Maybe Text)
  , pdsSpec :: !(Maybe Text)
  , pdsProof :: !(Maybe Text)
  , pdsReqs :: ![Text]
  , pdsHeadline :: !Bool
  , pdsPlainBody :: !Text
  }
  deriving (Eq, Show)

instance ToJSON ParsedDocSpec where
  toJSON p =
    object
      [ "abstract" .= pdsAbstract p
      , "english" .= pdsEnglish p
      , "spec" .= pdsSpec p
      , "proof" .= pdsProof p
      , "reqs" .= pdsReqs p
      , "headline" .= pdsHeadline p
      , "plain_body" .= pdsPlainBody p
      ]

-- Sidecar cache --------------------------------------------------------

-- | Synthesized document-level abstract cached in a sidecar file.
data SidecarAbstract = SidecarAbstract
  { saFilesSha256 :: !Text
  , saText :: !Text
  , saGeneratedAt :: !Text
  , saModel :: !Text
  }
  deriving (Eq, Show)

instance ToJSON SidecarAbstract where
  toJSON a =
    object
      [ "files_sha256" .= saFilesSha256 a
      , "text" .= saText a
      , "generated_at" .= saGeneratedAt a
      , "model" .= saModel a
      ]

instance FromJSON SidecarAbstract where
  parseJSON = withObject "SidecarAbstract" $ \o ->
    SidecarAbstract
      <$> o .: "files_sha256"
      <*> o .: "text"
      <*> o .:? "generated_at" .!= ""
      <*> o .:? "model" .!= ""

-- | Synthesized declaration prose cached and hash-locked to source SHA-256.
data SidecarEntry = SidecarEntry
  { seSourceSha256 :: !Text
  , seEnglish :: !Text
  , seSpec :: !Text
  , seProofSummary :: !(Maybe Text)
  , seGeneratedAt :: !Text
  , seModel :: !Text
  }
  deriving (Eq, Show)

instance ToJSON SidecarEntry where
  toJSON e =
    object
      [ "source_sha256" .= seSourceSha256 e
      , "english" .= seEnglish e
      , "spec" .= seSpec e
      , "proof_summary" .= seProofSummary e
      , "generated_at" .= seGeneratedAt e
      , "model" .= seModel e
      ]

instance FromJSON SidecarEntry where
  parseJSON = withObject "SidecarEntry" $ \o ->
    SidecarEntry
      <$> o .: "source_sha256"
      <*> o .: "english"
      <*> o .:? "spec" .!= ""
      <*> o .:? "proof_summary"
      <*> o .:? "generated_at" .!= ""
      <*> o .:? "model" .!= ""

-- | On-disk JSON sidecar mapping declarations to hash-locked prose.
data SidecarFile = SidecarFile
  { sfVersion :: !Int
  , sfDocAbstract :: !(Maybe SidecarAbstract)
  , sfBlocks :: !(Map Text SidecarEntry)
  }
  deriving (Eq, Show)

instance ToJSON SidecarFile where
  toJSON sf =
    object
      [ "version" .= sfVersion sf
      , "doc_abstract" .= sfDocAbstract sf
      , "blocks" .= sfBlocks sf
      ]

instance FromJSON SidecarFile where
  parseJSON = withObject "SidecarFile" $ \o ->
    SidecarFile
      <$> o .:? "version" .!= 1
      <*> o .:? "doc_abstract"
      <*> o .:? "blocks" .!= M.empty

emptySidecarFile :: SidecarFile
emptySidecarFile = SidecarFile 1 Nothing M.empty

-- | Compute the content hash of a 'LiterateDoc' for abstract staleness checks.
docContentHash :: LiterateDoc -> Text
docContentHash doc =
  sha256Hex
    ( TE.encodeUtf8
        ( T.intercalate
            "\n"
            (T.pack (ldActiveFile doc) : [lbId b <> ":" <> lbContentHash b | b <- ldBlocks doc])
        )
    )

-- | Compute the sidecar file path: either @$FISHER_HOME/literate/<sha256>.json@
-- or @<repo>/.fisher/literate.json@ when @inRepo@ is 'True'.
sidecarPathFor :: FilePath -> FilePath -> Bool -> FilePath
sidecarPathFor fisherHome canonicalFile inRepo
  | inRepo =
      let baseDir =
            if takeExtension canonicalFile == ".lean"
              then takeDirectory canonicalFile
              else canonicalFile
       in baseDir </> ".fisher" </> "literate.json"
  | otherwise =
      fisherHome
        </> "literate"
        </> T.unpack (sha256Hex (TE.encodeUtf8 (T.pack canonicalFile)))
          <> ".json"

loadSidecar :: FilePath -> IO (Maybe SidecarFile)
loadSidecar path = do
  res <- try (BS.readFile path) :: IO (Either IOException BS.ByteString)
  pure $ case res of
    Left _ -> Nothing
    Right bs -> case eitherDecodeStrict bs of
      Right sf -> Just sf
      Left _ -> Nothing

saveSidecar :: FilePath -> SidecarFile -> IO ()
saveSidecar path sf =
  atomicWriteFile ".literate_.tmp" path (LBS.toStrict (encode sf))

-- | Merge a 'SidecarFile' into a 'LiterateDoc' using exact precedence:
-- @ProseInSource > ProseSidecarFresh > ProseSidecarStale > ProseFallback@.
applySidecar :: SidecarFile -> LiterateDoc -> LiterateDoc
applySidecar sf doc =
  let blocks' = map applyBlock (ldBlocks doc)
      (absTxt', absSrc') = applyAbstract (ldAbstract doc) (ldAbstractSource doc)
   in doc
        { ldBlocks = blocks'
        , ldAbstract = absTxt'
        , ldAbstractSource = absSrc'
        }
  where
    docHash = docContentHash doc
    applyAbstract curTxt curSrc
      | curSrc == ProseInSource = (curTxt, curSrc)
      | otherwise = case sfDocAbstract sf of
          Nothing -> (curTxt, curSrc)
          Just sa ->
            let src =
                  if saFilesSha256 sa == docHash
                    then ProseSidecarFresh
                    else ProseSidecarStale
                txt = if T.null (T.strip (saText sa)) then curTxt else saText sa
             in (txt, src)
    applyBlock blk
      | lbProseSource blk == ProseInSource = blk
      | otherwise = case M.lookup (lbId blk) (sfBlocks sf) of
          Nothing -> blk
          Just entry ->
            let fresh = seSourceSha256 entry == lbContentHash blk
                src = if fresh then ProseSidecarFresh else ProseSidecarStale
                eng = if T.null (T.strip (seEnglish entry)) then lbEnglish blk else seEnglish entry
                spc = if T.null (T.strip (seSpec entry)) then lbSpec blk else seSpec entry
                prf = seProofSummary entry <|> lbProofSummary blk
             in blk
                  { lbProseSource = src
                  , lbEnglish = eng
                  , lbSpec = spc
                  , lbProofSummary = prf
                  }

-- | Extract a non-stale structural statement fallback from @lbLean@ when
-- synthesis omits @spec@ or when @lbSpec@ holds stale sidecar prose.
structuralSpecFallback :: LiterateBlock -> Text
structuralSpecFallback blk =
  let normalizedLean = T.replace "\r\n" "\n" (lbLean blk)
      rawLines = T.splitOn "\n" normalizedLean
      maskedLines = case maskSource (T.unpack normalizedLean) of
        Right ms -> T.splitOn "\n" (T.pack ms)
        Left _ -> rawLines
      kwCol = case maskedLines of
        (l : _) -> T.length (T.takeWhile isSpace l)
        [] -> 0
      (k, cut) = statementEnd kwCol maskedLines
      sel = take (k + 1) rawLines
      sel' = case reverse sel of
        (l : before) -> reverse before <> [T.take cut l]
        [] -> []
      stmt = T.drop kwCol (T.intercalate "\n" sel')
      cleaned = cleanStatement stmt
   in if T.null (T.strip cleaned)
        then T.strip normalizedLean
        else cleaned

-- | Construct fresh 'SidecarEntry' values from parsed synthesis responses.
-- If the synthesis response returns an empty @spec@ for a block whose
-- current prose came from a stale sidecar ('ProseSidecarStale'), fall back
-- to 'structuralSpecFallback' rather than copying the stale 'lbSpec'.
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
          let spc'
                | not (T.null (T.strip spc)) = spc
                | lbProseSource b == ProseSidecarStale = structuralSpecFallback b
                | otherwise = lbSpec b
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

-- Doc-Spec Parser ------------------------------------------------------

data TagKind
  = TagPlain
  | TagAbstract
  | TagEnglish
  | TagSpec
  | TagProof
  | TagReq
  deriving (Eq, Show)

-- | Parse lightweight @\@abstract:@, @\@english:@, @\@spec:@, @\@proof:@,
-- @\@req:@, and @\@headline@ tags from a @\/-- ... -\/@ or @\/-! ... -\/@
-- doc comment (or raw comment body).
parseDocSpec :: Text -> ParsedDocSpec
parseDocSpec raw =
  let cleaned = stripDocDelims raw
      chunks = splitTagChunks cleaned
      collectProse tag =
        let xs = [normalizeProseChunk txt | (t, txt) <- chunks, t == tag]
            nonEmptyXs = filter (not . T.null) xs
         in if null nonEmptyXs then Nothing else Just (T.intercalate "\n" nonEmptyXs)
      collectSpec =
        let xs = [dedentAndTrim txt | (t, txt) <- chunks, t == TagSpec]
            nonEmptyXs = filter (not . T.null) xs
         in if null nonEmptyXs then Nothing else Just (T.intercalate "\n" nonEmptyXs)
      reqs =
        nubOrd
          [ tok
          | (TagReq, txt) <- chunks
          , tok <- T.split (\c -> c == ',' || isSpace c) txt
          , not (T.null tok)
          ]
      hasHead = hasHeadlineFlag cleaned
      plain = fromMaybe "" (collectProse TagPlain)
   in ParsedDocSpec
        { pdsAbstract = collectProse TagAbstract
        , pdsEnglish = collectProse TagEnglish
        , pdsSpec = collectSpec
        , pdsProof = collectProse TagProof
        , pdsReqs = reqs
        , pdsHeadline = hasHead
        , pdsPlainBody = plain
        }
  where
    stripDocDelims t0 =
      let s0 = T.strip (T.replace "\r\n" "\n" t0)
          s1
            | "/--" `T.isPrefixOf` s0 = T.drop 3 s0
            | "/-!" `T.isPrefixOf` s0 = T.drop 3 s0
            | "/-" `T.isPrefixOf` s0 = T.drop 2 s0
            | otherwise = s0
          s2 = T.stripEnd s1
          s3 = if "-/" `T.isSuffixOf` s2 then T.dropEnd 2 s2 else s2
       in dedentAndTrim s3

    normalizeProseChunk txt =
      let ls = trimBlankLines (map T.strip (T.splitOn "\n" txt))
       in T.intercalate "\n" ls

hasHeadlineFlag :: Text -> Bool
hasHeadlineFlag = go True
  where
    go prevSp t
      | T.null t = False
      | prevSp, Just _ <- matchHeadline t = True
      | Just (c, rest) <- T.uncons t = go (isSpace c) rest
      | otherwise = False

matchHeadline :: Text -> Maybe Text
matchHeadline t = do
  rest <- T.stripPrefix "@headline" t
  case T.uncons rest of
    Nothing -> Just ""
    Just (':', afterColon) -> Just afterColon
    Just (c, _) | isSpace c -> Just rest
    _ -> Nothing

splitTagChunks :: Text -> [(TagKind, Text)]
splitTagChunks input = go True TagPlain [] input
  where
    flush tag acc =
      let txt = T.pack (reverse acc)
       in [(tag, txt) | not (T.null (T.strip txt))]
    go prevSp curTag acc rest
      | T.null rest = flush curTag acc
      | prevSp, Just (nextTag, afterTag) <- matchTag rest =
          flush curTag acc <> go True nextTag [] afterTag
      | prevSp, Just afterHeadline <- matchHeadline rest =
          flush curTag acc <> go True TagPlain [] afterHeadline
      | Just (c, tl) <- T.uncons rest =
          go (isSpace c) curTag (c : acc) tl
      | otherwise = flush curTag acc

    matchTag t =
      (TagAbstract,) <$> T.stripPrefix "@abstract:" t
        <|> (TagEnglish,) <$> T.stripPrefix "@english:" t
        <|> (TagSpec,) <$> T.stripPrefix "@spec:" t
        <|> (TagProof,) <$> T.stripPrefix "@proof:" t
        <|> (TagReq,) <$> T.stripPrefix "@req:" t
        <|> (TagReq,) <$> T.stripPrefix "@reqs:" t

dedentAndTrim :: Text -> Text
dedentAndTrim txt =
  let ls0 = trimBlankLines (T.splitOn "\n" (T.replace "\r\n" "\n" txt))
      nonEmptyIndents =
        [ T.length (T.takeWhile isSpace l)
        | l <- ls0
        , not (T.null (T.strip l))
        ]
      minIndent = case nonEmptyIndents of
        [] -> 0
        xs -> minimum xs
      ls1 = map (T.stripEnd . dropUpTo minIndent) ls0
   in T.strip (T.intercalate "\n" ls1)
  where
    dropUpTo n l =
      let sp = T.length (T.takeWhile isSpace l)
          d = min n sp
       in T.drop d l

trimBlankLines :: [Text] -> [Text]
trimBlankLines = reverse . dropWhile isBlank . reverse . dropWhile isBlank
  where
    isBlank = T.null . T.strip

-- Building LiterateDoc -------------------------------------------------

-- | Analyze an on-disk Lean 4 file or Lake directory into a 'LiterateDoc',
-- automatically applying any saved hash-locked sidecar prose cache.
buildLiterateDoc :: FilePath -> FilePath -> Maybe FilePath -> IO (Either Text LiterateDoc)
buildLiterateDoc fisherHome rawPath maybeActive = do
  res <- analyzePath rawPath
  case res of
    Left err -> pure (Left err)
    Right graph -> buildFromGraph fisherHome False Nothing graph maybeActive

-- | Analyze in-memory uploaded files (under an @upload:...@ root handle) into
-- a 'LiterateDoc', applying any matching cached sidecar under @fisherHome@.
buildLiterateDocFromFiles :: FilePath -> Text -> [(FilePath, Text)] -> Maybe FilePath -> IO (Either Text LiterateDoc)
buildLiterateDocFromFiles fisherHome uploadRoot files maybeActive =
  let sortedInputs = sortOn fst [(normalise rel, txt) | (rel, txt) <- files]
      triples = [(rel, moduleOf "" rel, txt) | (rel, txt) <- sortedInputs]
      isSingle = length triples == 1
   in case analyzeFiles (T.unpack uploadRoot) isSingle triples of
        Left err -> pure (Left err)
        Right graph -> buildFromGraph fisherHome True (Just uploadRoot) graph maybeActive

buildFromGraph
  :: FilePath
  -> Bool
  -> Maybe Text
  -> ForensicsGraph
  -> Maybe FilePath
  -> IO (Either Text LiterateDoc)
buildFromGraph fisherHome isUpload maybeUploadRoot graph maybeActive = do
  let projectFiles = sort (fgFiles graph)
  eActive <- chooseActiveFile isUpload graph projectFiles maybeActive
  case eActive of
    Left err -> pure (Left err)
    Right activeRel -> do
      let baseDoc = assembleDoc isUpload maybeUploadRoot graph projectFiles activeRel
          docHash = docContentHash baseDoc
          activeAbs =
            if fgIsSingleFile graph
              then fgRoot graph
              else fgRoot graph </> activeRel
          rawCandidates =
            if isUpload
              then
                [ (True, sidecarPathFor fisherHome (fgRoot graph </> activeRel) False)
                , (fgIsSingleFile graph, sidecarPathFor fisherHome (fgRoot graph) False)
                ]
              else
                [ (True, sidecarPathFor fisherHome activeAbs False)
                , (fgIsSingleFile graph, sidecarPathFor fisherHome (fgRoot graph) False)
                , (False, sidecarPathFor fisherHome (fgRoot graph) True)
                ]
          sidecarCandidates = dedupByPath rawCandidates
      loadedSidecars <- mapMaybeM (loadCandidate docHash) sidecarCandidates
      let mergedSidecar = foldr mergeSidecars emptySidecarFile loadedSidecars
          docWithSidecar =
            if null loadedSidecars
              then baseDoc
              else applySidecar mergedSidecar baseDoc
      pure (Right docWithSidecar)
  where
    dedupByPath [] = []
    dedupByPath ((isSpec, p) : xs) = (isSpec, p) : dedupByPath (filter ((/= p) . snd) xs)
    mapMaybeM f xs = mapMaybe id <$> mapM f xs
    loadCandidate docHash (isFileSpecific, path) = do
      mSf <- loadSidecar path
      pure (fmap (scopeAbstract docHash isFileSpecific) mSf)
    scopeAbstract docHash isFileSpecific sf
      | isFileSpecific = sf
      | otherwise =
          case sfDocAbstract sf of
            Just sa | saFilesSha256 sa == docHash -> sf
            _ -> sf {sfDocAbstract = Nothing}
    -- Earlier candidates in sidecarCandidates take precedence over later ones.
    mergeSidecars hi lo =
      SidecarFile
        { sfVersion = sfVersion hi
        , sfDocAbstract = sfDocAbstract hi <|> sfDocAbstract lo
        , sfBlocks = M.union (sfBlocks hi) (sfBlocks lo)
        }

chooseActiveFile
  :: Bool
  -> ForensicsGraph
  -> [FilePath]
  -> Maybe FilePath
  -> IO (Either Text FilePath)
chooseActiveFile isUpload graph projectFiles maybeReq = case maybeReq of
  Nothing -> firstOrErr
  Just rawReq
    | T.null (T.strip (T.pack rawReq)) -> firstOrErr
    | otherwise ->
        let reqNorm = normalise rawReq
         in case find (\f -> normalise f == reqNorm) projectFiles of
              Just f -> pure (Right f)
              Nothing -> do
                canonMatch <-
                  if isUpload
                    then pure Nothing
                    else matchCanonical reqNorm
                case canonMatch of
                  Just f -> pure (Right f)
                  Nothing ->
                    case [f | f <- projectFiles, takeFileName f == reqNorm] of
                      [f] -> pure (Right f)
                      _ -> pure (Left ("Requested file not found in project: " <> T.pack rawReq))
  where
    firstOrErr = case projectFiles of
      (f : _) -> pure (Right f)
      [] -> pure (Left "No .lean files found in project")
    matchCanonical reqNorm = do
      eReq <- try (canonicalizePath reqNorm) :: IO (Either IOException FilePath)
      case eReq of
        Left _ -> pure Nothing
        Right canonReq
          | fgIsSingleFile graph && canonReq == fgRoot graph ->
              pure (listToMaybe projectFiles)
          | otherwise ->
              let relCandidate = normalise (makeRelative (fgRoot graph) canonReq)
               in pure (find (\f -> normalise f == relCandidate) projectFiles)

assembleDoc
  :: Bool
  -> Maybe Text
  -> ForensicsGraph
  -> [FilePath]
  -> FilePath
  -> LiterateDoc
assembleDoc isUpload maybeUploadRoot graph projectFiles activeRel =
  let srcLines = M.findWithDefault V.empty activeRel (fgSourceLines graph)
      activeNodes =
        sortOn
          fnStartLine
          [ n
          | nid <- fgOrder graph
          , Just n <- [M.lookup nid (fgNodes graph)]
          , normalise (fnFile n) == normalise activeRel
          ]
      annotated = annotateNodes srcLines activeNodes
      blocks = map (buildBlock graph srcLines) annotated
      allSources = M.elems (fgSourceLines graph)
      hasMacroSupport =
        any ("FisherLiterate.lean" ==) (map takeFileName projectFiles)
          || any fileUsesMacro allSources
      title =
        let m = moduleOf "" activeRel
         in if T.null m then T.pack (takeFileName activeRel) else m
      fileText = T.intercalate "\n" (V.toList srcLines)
      moduleDocRaw = extractFirstModuleDoc fileText
      moduleParsed = parseDocSpec <$> moduleDocRaw
      explicitAbstract =
        (moduleParsed >>= \p -> pdsAbstract p <|> nonEmptyText (pdsPlainBody p) <|> pdsEnglish p)
          <|> listToMaybe (mapMaybe ((>>= pdsAbstract) . baDocSpec . snd) annotated)
      unprovedCount = length [b | b <- blocks, lbStatus b == StatusUnproved]
      thmCount = length [b | b <- blocks, lbKind b `elem` ["theorem", "lemma"]]
      fallbackAbstract =
        "Module `"
          <> title
          <> "`: "
          <> showT (length blocks)
          <> " declarations ("
          <> showT thmCount
          <> " theorems, "
          <> showT unprovedCount
          <> " unproved)."
      (absTxt, absSrc) = case explicitAbstract of
        Just a -> (a, ProseInSource)
        Nothing -> (fallbackAbstract, ProseFallback)
      activeFileFlags =
        [ ff
        | ff <- fgFileFlags graph
        , normalise (ffFile ff) == normalise activeRel
        ]
      rootPath = case maybeUploadRoot of
        Just up -> T.unpack up
        Nothing -> fgRoot graph
   in LiterateDoc
        { ldRoot = rootPath
        , ldActiveFile = activeRel
        , ldProjectFiles = projectFiles
        , ldTitle = title
        , ldAbstract = absTxt
        , ldAbstractSource = absSrc
        , ldBlocks = blocks
        , ldFileFlags = activeFileFlags
        , ldHasMacroSupport = hasMacroSupport
        , ldVerificationTier = TierStatic
        , ldCheckerCommand = Nothing
        , ldIsUpload = isUpload
        }

fileUsesMacro :: V.Vector Text -> Bool
fileUsesMacro ls = any checkLine (V.toList ls)
  where
    checkLine l =
      let s = T.stripStart l
       in ("import " `T.isPrefixOf` s && "FisherLiterate" `T.isInfixOf` s)
            || ("literate_spec" `T.isPrefixOf` s && maybe True isSpaceAfter (T.stripPrefix "literate_spec" s))
    isSpaceAfter rest = case T.uncons rest of
      Nothing -> True
      Just (c, _) -> isSpace c

data BlockAnnotation = BlockAnnotation
  { baDocSpec :: !(Maybe ParsedDocSpec)
  , baMacroSpec :: !(Maybe ParsedDocSpec)
  , baAnnoStartLine :: !Int
  -- ^ 1-based earliest line of preceding annotation (or fnStartLine if none)
  , baEndLine :: !Int
  -- ^ 1-based end line adjusted so preceding declarations never swallow a following literate_spec
  }

annotateNodes :: V.Vector Text -> [ForensicsNode] -> [(ForensicsNode, BlockAnnotation)]
annotateNodes srcLines nodes =
  let rawPairs = go 0 nodes
      starts = drop 1 (map (\(_, ba) -> baAnnoStartLine ba) rawPairs) <> [V.length srcLines + 1]
   in [ ( n
        , ba
            { baEndLine = trimEndBefore srcLines (fnStartLine n) (min (fnEndLine n) (nextAnno - 1))
            }
        )
      | ((n, ba), nextAnno) <- zip rawPairs starts
      ]
  where
    go _ [] = []
    go minIdx (n : rest) =
      let ann = extractPrecedingAnnotation srcLines minIdx (fnStartLine n)
          nextMin = fnStartLine n -- 1-based start line == 0-based line immediately after it
       in (n, ann {baEndLine = fnEndLine n}) : go nextMin rest

trimEndBefore :: V.Vector Text -> Int -> Int -> Int
trimEndBefore srcLines startLine capLine =
  let rawEnd = max startLine capLine
   in go (rawEnd - 1) + 1
  where
    startIdx = max 0 (startLine - 1)
    go i
      | i <= startIdx = startIdx
      | i >= V.length srcLines = go (i - 1)
      | T.null (T.strip (srcLines V.! i)) = go (i - 1)
      | otherwise = i

extractPrecedingAnnotation :: V.Vector Text -> Int -> Int -> BlockAnnotation
extractPrecedingAnnotation srcLines minIdx startLine =
  let startIdx = max 0 (startLine - 1)
      (mDoc, mMacro, earliestIdx) = walkUp (startIdx - 1) Nothing Nothing startIdx
   in BlockAnnotation
        { baDocSpec = mDoc
        , baMacroSpec = mMacro
        , baAnnoStartLine = earliestIdx + 1
        , baEndLine = startLine
        }
  where
    walkUp j mDoc mMacro earliest
      | j < minIdx || j < 0 = (mDoc, mMacro, earliest)
      | j >= V.length srcLines = walkUp (j - 1) mDoc mMacro earliest
      | otherwise =
          let l = srcLines V.! j
              s = T.strip l
           in if
                | T.null s -> walkUp (j - 1) mDoc mMacro earliest
                | "--" `T.isPrefixOf` s -> walkUp (j - 1) mDoc mMacro earliest
                | isAttrLine s -> walkUp (j - 1) mDoc mMacro (min earliest j)
                | isDocCommentEnd s ->
                    case findDocCommentOpen srcLines minIdx j of
                      Just (openIdx, isDeclDoc, rawDoc)
                        | isDeclDoc ->
                            let parsed = parseDocSpec rawDoc
                                mDoc' = mDoc <|> Just parsed
                             in walkUp (openIdx - 1) mDoc' mMacro (min earliest openIdx)
                        | otherwise ->
                            -- Stop at module docstring /-! ... -/
                            (mDoc, mMacro, earliest)
                      Nothing -> (mDoc, mMacro, earliest)
                | isNothing mMacro, Just (macroStart, macroText) <- findLiterateSpecAbove srcLines minIdx j ->
                    let parsedMacro = parseLiterateSpecBlock macroText
                     in walkUp (macroStart - 1) mDoc (Just parsedMacro) (min earliest macroStart)
                | otherwise -> (mDoc, mMacro, earliest)

    isAttrLine s = "@[" `T.isPrefixOf` s && "]" `T.isSuffixOf` s
    isDocCommentEnd s = "-/" `T.isSuffixOf` s

findDocCommentOpen :: V.Vector Text -> Int -> Int -> Maybe (Int, Bool, Text)
findDocCommentOpen srcLines minIdx endIdx = go endIdx
  where
    go i
      | i < minIdx || i < 0 = Nothing
      | otherwise =
          let l = srcLines V.! i
              s = T.stripStart l
           in if
                | "/--" `T.isPrefixOf` s ->
                    Just (i, True, sliceIdx srcLines i endIdx)
                | "/-!" `T.isPrefixOf` s ->
                    Just (i, False, sliceIdx srcLines i endIdx)
                | "/-" `T.isPrefixOf` s ->
                    Just (i, False, sliceIdx srcLines i endIdx)
                | i < endIdx && "-/" `T.isSuffixOf` T.stripEnd l ->
                    Nothing
                | otherwise -> go (i - 1)

findLiterateSpecAbove :: V.Vector Text -> Int -> Int -> Maybe (Int, Text)
findLiterateSpecAbove srcLines minIdx endIdx = go endIdx
  where
    go i
      | i < minIdx || i < 0 = Nothing
      | otherwise =
          let l = srcLines V.! i
              s = T.stripStart l
           in if
                | startsLiterateSpec s ->
                    Just (i, sliceIdx srcLines i endIdx)
                | T.null (T.strip l) ->
                    Nothing
                | isIndented l ->
                    go (i - 1)
                | otherwise ->
                    Nothing
    startsLiterateSpec s = case T.stripPrefix "literate_spec" s of
      Just rest -> maybe True (isSpace . fst) (T.uncons rest)
      Nothing -> False
    isIndented l = maybe False (isSpace . fst) (T.uncons l)

-- | Parse a @literate_spec@ macro block into a 'ParsedDocSpec'.
parseLiterateSpecBlock :: Text -> ParsedDocSpec
parseLiterateSpecBlock raw =
  let afterHead = maybe raw T.stripStart (T.stripPrefix "literate_spec" (T.stripStart raw))
      toks = tokenizeMacro afterHead
   in parseTokens toks emptyParsed
  where
    emptyParsed = ParsedDocSpec Nothing Nothing Nothing Nothing [] True ""

    parseTokens ts acc = case ts of
      (MStr s : rest) | isNothing (pdsEnglish acc) && isNothing (pdsSpec acc) && null (pdsReqs acc) ->
        parseTokens rest acc {pdsEnglish = nonEmptyText s}
      (MWord "english" : rest) ->
        case takeStrAfterAssign rest of
          Just (s, rest') -> parseTokens rest' acc {pdsEnglish = nonEmptyText s}
          Nothing -> parseTokens rest acc
      (MWord "spec" : rest) ->
        case takeStrAfterAssign rest of
          Just (s, rest') -> parseTokens rest' acc {pdsSpec = nonEmptyText s}
          Nothing -> parseTokens rest acc
      (MWord "proof" : rest) ->
        case takeStrAfterAssign rest of
          Just (s, rest') -> parseTokens rest' acc {pdsProof = nonEmptyText s}
          Nothing -> parseTokens rest acc
      (MWord "req" : rest) ->
        let (rs, rest') = takeReqs rest
         in parseTokens rest' acc {pdsReqs = nubOrd (pdsReqs acc <> rs)}
      (MWord "headline" : rest) ->
        parseTokens rest acc {pdsHeadline = True}
      (_ : rest) -> parseTokens rest acc
      [] -> acc

    takeStrAfterAssign = \case
      (MOp ":=" : MStr s : rest) -> Just (s, rest)
      (MOp ":" : MStr s : rest) -> Just (s, rest)
      (MStr s : rest) -> Just (s, rest)
      _ -> Nothing

    takeReqs ts0 =
      let ts1 = case ts0 of
            (MOp ":=" : r) -> r
            (MOp ":" : r) -> r
            r -> r
       in case ts1 of
            (MStr s : rest) -> (splitReqs s, rest)
            (MBracketOpen : rest) ->
              let (inside, after) = break (== MBracketClose) rest
                  strs = concat [splitReqs s | MStr s <- inside]
                  words' = [w | MWord w <- inside]
               in (strs <> words', drop 1 after)
            _ -> ([], ts1)

    splitReqs txt =
      [ tok
      | tok <- T.split (\c -> c == ',' || isSpace c) txt
      , not (T.null tok)
      ]

data MacroTok
  = MStr !Text
  | MWord !Text
  | MOp !Text
  | MBracketOpen
  | MBracketClose
  deriving (Eq, Show)

tokenizeMacro :: Text -> [MacroTok]
tokenizeMacro = go
  where
    go t = case T.uncons t of
      Nothing -> []
      Just (c, rest)
        | isSpace c -> go rest
        | c == '"' ->
            let (str, rest') = readStr [] rest
             in MStr str : go rest'
        | c == '[' -> MBracketOpen : go rest
        | c == ']' -> MBracketClose : go rest
        | c == ',' -> go rest
        | ":=" `T.isPrefixOf` t -> MOp ":=" : go (T.drop 2 t)
        | c == ':' -> MOp ":" : go rest
        | isWordChar c ->
            let w = T.takeWhile isWordChar t
             in MWord w : go (T.drop (T.length w) t)
        | otherwise -> go rest
    isWordChar c = isAlphaNum c || c == '_' || c == '-' || c == '.'
    readStr acc r = case T.uncons r of
      Nothing -> (T.pack (reverse acc), "")
      Just ('"', rest) -> (T.pack (reverse acc), rest)
      Just ('\\', rest) -> case T.uncons rest of
        Nothing -> (T.pack (reverse acc), "")
        Just ('n', rest2) -> readStr ('\n' : acc) rest2
        Just ('t', rest2) -> readStr ('\t' : acc) rest2
        Just (esc, rest2) -> readStr (esc : acc) rest2
      Just (ch, rest) -> readStr (ch : acc) rest

-- | Extract the first @\/-! ... -\/@ module doc comment from a Lean file,
-- ignoring occurrences inside strings, @--@ line comments, or @\/--@ decl comments.
extractFirstModuleDoc :: Text -> Maybe Text
extractFirstModuleDoc src = go (T.unpack (T.replace "\r\n" "\n" src))
  where
    go [] = Nothing
    go s@('-' : '-' : _) = go (drop 1 (dropWhile (/= '\n') s))
    go ('"' : rest) = go (skipString rest)
    go ('/' : '-' : '!' : rest) = Just (T.pack (readBlock 1 rest))
    go ('/' : '-' : rest) = go (skipBlock 1 rest)
    go (_ : rest) = go rest

    skipString [] = []
    skipString ('\\' : _ : r) = skipString r
    skipString ('"' : r) = r
    skipString (_ : r) = skipString r

    skipBlock :: Int -> String -> String
    skipBlock _ [] = []
    skipBlock d ('-' : '/' : r)
      | d == 1 = r
      | otherwise = skipBlock (d - 1) r
    skipBlock d ('/' : '-' : r) = skipBlock (d + 1) r
    skipBlock d (_ : r) = skipBlock d r

    readBlock :: Int -> String -> String
    readBlock _ [] = []
    readBlock d ('-' : '/' : r)
      | d == 1 = []
      | otherwise = '-' : '/' : readBlock (d - 1) r
    readBlock d ('/' : '-' : r) = '/' : '-' : readBlock (d + 1) r
    readBlock d (c : r) = c : readBlock d r

buildBlock :: ForensicsGraph -> V.Vector Text -> (ForensicsNode, BlockAnnotation) -> LiterateBlock
buildBlock graph srcLines (n, ann) =
  let startLine = fnStartLine n
      endLine = baEndLine ann
      leanSrc = sliceLines srcLines startLine endLine
      contentHash = sha256Hex (TE.encodeUtf8 leanSrc)
      mergedSpec = mergeParsed (baMacroSpec ann) (baDocSpec ann)
      hasMacro = isJust (baMacroSpec ann)
      hasStructuredInSource =
        hasMacro
          || maybe False (\p -> isJust (pdsEnglish p) || isJust (pdsSpec p) || isJust (pdsProof p)) mergedSpec
      proseSource = if hasStructuredInSource then ProseInSource else ProseFallback
      reqs = maybe [] pdsReqs mergedSpec
      hasHeadlineTag = maybe False pdsHeadline mergedSpec
      role =
        if hasHeadlineTag || hasMacro || (not (fnPrivate n) && fnKind n `elem` [KTheorem, KAxiom])
          then RoleHeadline
          else RoleDetail
      fallbackEng = fallbackEnglish n
      english =
        fromMaybe
          fallbackEng
          ( (mergedSpec >>= pdsEnglish)
              <|> (mergedSpec >>= nonEmptyText . pdsPlainBody)
          )
      specText = fromMaybe (cleanStatement (fnStatement n)) (mergedSpec >>= pdsSpec)
      proofSummary = mergedSpec >>= pdsProof
      mCone = computeTrustCone graph (fnId n)
      trustSummary = formatTrustSummary n mCone
      status = deriveStatus n mCone
   in LiterateBlock
        { lbId = fnId n
        , lbShortName = fnShortName n
        , lbNamespace = fnNamespace n
        , lbKind = kindText (fnKind n)
        , lbFile = fnFile n
        , lbStartLine = startLine
        , lbEndLine = endLine
        , lbRole = role
        , lbContentHash = contentHash
        , lbRequirementIds = reqs
        , lbEnglish = english
        , lbSpec = specText
        , lbLean = leanSrc
        , lbProofSummary = proofSummary
        , lbProseSource = proseSource
        , lbStatus = status
        , lbVerificationTier = TierStatic
        , lbActiveAgent = Nothing
        , lbStagedChange = Nothing
        , lbFlags = map flagText (fnFlags n)
        , lbTrustSummary = trustSummary
        }

mergeParsed :: Maybe ParsedDocSpec -> Maybe ParsedDocSpec -> Maybe ParsedDocSpec
mergeParsed Nothing b = b
mergeParsed a Nothing = a
mergeParsed (Just a) (Just b) =
  Just
    ParsedDocSpec
      { pdsAbstract = pdsAbstract a <|> pdsAbstract b
      , pdsEnglish = pdsEnglish a <|> pdsEnglish b <|> nonEmptyText (pdsPlainBody b)
      , pdsSpec = pdsSpec a <|> pdsSpec b
      , pdsProof = pdsProof a <|> pdsProof b
      , pdsReqs = nubOrd (pdsReqs a <> pdsReqs b)
      , pdsHeadline = pdsHeadline a || pdsHeadline b
      , pdsPlainBody =
          if T.null (T.strip (pdsPlainBody a)) then pdsPlainBody b else pdsPlainBody a
      }

fallbackEnglish :: ForensicsNode -> Text
fallbackEnglish n =
  let k = capitalizeWord (kindText (fnKind n))
      base = k <> " `" <> fnShortName n <> "` in `" <> fnNamespace n <> "`."
      note
        | FlagSorry `elem` fnFlags n = " (unproved: sorry)"
        | FlagAxiom `elem` fnFlags n = " (postulated axiom)"
        | otherwise = ""
   in base <> note

capitalizeWord :: Text -> Text
capitalizeWord t = case T.uncons t of
  Nothing -> ""
  Just (c, rest) -> T.cons (toUpper c) rest

cleanStatement :: Text -> Text
cleanStatement raw =
  let s0 = T.stripEnd (T.replace "\r\n" "\n" raw)
      s1 = fromMaybe s0 (stripTrailingKw ":=" s0 <|> stripTrailingKw "where" s0)
   in dedentAndTrim s1
  where
    stripTrailingKw kw txt = do
      prefix <- T.stripSuffix kw txt
      if T.null prefix || maybe True (isSpace . snd) (T.unsnoc prefix)
        then Just (T.stripEnd prefix)
        else Nothing

deriveStatus :: ForensicsNode -> Maybe TrustCone -> BlockStatus
deriveStatus n mCone =
  let directFlags = fnFlags n
      hasSorry =
        FlagSorry `elem` directFlags
          || maybe False (not . null . tcSorries) mCone
      hasAxiom =
        FlagAxiom `elem` directFlags
          || maybe False (not . null . tcAxioms) mCone
      hasFlagged =
        any (`elem` [FlagUnsafe, FlagNativeDecide, FlagAliasDef]) directFlags
          || maybe
            False
            ( \tc ->
                not (null (tcUnsafes tc))
                  || not (null (tcNativeDecides tc))
                  || not (null (tcAliasDefs tc))
            )
            mCone
   in if
        | hasSorry || hasAxiom -> StatusUnproved
        | hasFlagged -> StatusFlagged
        | otherwise -> StatusChecked

formatTrustSummary :: ForensicsNode -> Maybe TrustCone -> Text
formatTrustSummary n = \case
  Nothing ->
    if null (fnFlags n)
      then "Trust cone: 1 decl, 0 sorries, 0 axioms"
      else "Trust cone: 1 decl [" <> T.intercalate ", " (map flagText (fnFlags n)) <> "]"
  Just tc ->
    let decls = tcReachableCount tc
        sorries = length (tcSorries tc)
        axioms = length (tcAxioms tc)
        unsafes = length (tcUnsafes tc)
        natives = length (tcNativeDecides tc)
        aliases = length (tcAliasDefs tc)
        extras =
          [showT unsafes <> " unsafe" | unsafes > 0]
            <> [showT natives <> " native_decide" | natives > 0]
            <> [showT aliases <> " alias_def" | aliases > 0]
        base =
          "Trust cone: "
            <> showT decls
            <> (if decls == 1 then " decl, " else " decls, ")
            <> showT sorries
            <> (if sorries == 1 then " sorry, " else " sorries, ")
            <> showT axioms
            <> (if axioms == 1 then " axiom" else " axioms")
     in if null extras then base else base <> " (" <> T.intercalate ", " extras <> ")"

sliceLines :: V.Vector Text -> Int -> Int -> Text
sliceLines v startLine endLine = sliceIdx v (max 0 (startLine - 1)) (max 0 (endLine - 1))

sliceIdx :: V.Vector Text -> Int -> Int -> Text
sliceIdx v i0 i1 =
  let lo = max 0 i0
      hi = min (V.length v - 1) i1
   in T.intercalate "\n" [v V.! i | i <- [lo .. hi], lo <= hi]

nonEmptyText :: Text -> Maybe Text
nonEmptyText t =
  let s = T.strip t
   in if T.null s then Nothing else Just s

showT :: (Show a) => a -> Text
showT = T.pack . show

-- Two-Axis Text Projection ---------------------------------------------

-- | Render a 'LiterateDoc' at the requested @(granularity, prosaicness)@
-- coordinates (@0..2@ each) for terminal inspection or plain-text export.
projectLiterateText :: Int -> Int -> LiterateDoc -> Text
projectLiterateText rawGran rawProse doc =
  let gran = max 0 (min 2 rawGran)
      prose = max 0 (min 2 rawProse)
      blocks = ldBlocks doc
      checkedCount = length [b | b <- blocks, lbStatus b `elem` [StatusChecked, StatusParanoidClean]]
      agentCount = length [b | b <- blocks, lbStatus b == StatusAgentWorking]
      summaryLine =
        showT checkedCount
          <> "/"
          <> showT (length blocks)
          <> " checked ("
          <> verificationTierText (ldVerificationTier doc)
          <> ")"
          <> if agentCount > 0 then ", " <> showT agentCount <> " agent working" else ""
      header =
        [ "# " <> ldTitle doc
        , ""
        , ldAbstract doc
        , ""
        , "[" <> summaryLine <> "]"
        ]
      visibleBlocks = case gran of
        0 -> []
        1 -> [b | b <- blocks, lbRole b == RoleHeadline]
        _ -> blocks
      renderedBlocks = concatMap (renderBlock gran prose) visibleBlocks
   in T.intercalate "\n" (header <> renderedBlocks)
  where
    renderBlock gran prose b =
      let staleTag = if lbProseSource b == ProseSidecarStale then " [stale]" else ""
          reqTag =
            if null (lbRequirementIds b)
              then ""
              else " [req: " <> T.intercalate ", " (lbRequirementIds b) <> "]"
          agentTag = case lbActiveAgent b of
            Just a -> " [agent: " <> a <> "]"
            Nothing -> ""
          titleLine =
            "## "
              <> lbKind b
              <> " "
              <> lbShortName b
              <> " ("
              <> blockStatusText (lbStatus b)
              <> ")"
              <> staleTag
              <> reqTag
              <> agentTag
          bodyText = case prose of
            0 -> lbEnglish b
            1 -> lbSpec b
            _ -> lbLean b
          proofPart = case (gran >= 2, prose < 2, lbProofSummary b) of
            (True, True, Just p) -> ["", "Proof idea: " <> p]
            _ -> []
          trustPart =
            if gran >= 2
              then ["", "_(" <> lbTrustSummary b <> ")_"]
              else []
       in ["", titleLine, "", bodyText] <> proofPart <> trustPart

-- Approach 2 Macro Scaffold & Guide ------------------------------------

-- | Zero-dependency Lean 4 macro module (@FisherLiterate.lean@) defining
-- @literate_spec@ syntax that expands directly into standard declarations.
fisherLiterateMacroSource :: Text
fisherLiterateMacroSource =
  T.unlines
    [ "/-!"
    , "# FisherLiterate — Zero-Dependency Code-First Literate Spec Macros"
    , ""
    , "Import this module (`import FisherLiterate`) to attach structured English,"
    , "readable specifications, requirement IDs, and proof summaries directly above"
    , "Lean 4 declarations. Macros expand directly to the underlying declaration"
    , "with zero extra axioms and zero kernel trust footprint (`comparator --paranoid` safe)."
    , "-/"
    , ""
    , "/-- Syntax category for structured literate specification clauses. -/"
    , "declare_syntax_cat literateClause"
    , ""
    , "syntax \"english\" \":=\" str : literateClause"
    , "syntax \"spec\" \":=\" str : literateClause"
    , "syntax \"req\" \":=\" str : literateClause"
    , "syntax \"proof\" \":=\" str : literateClause"
    , "syntax \"headline\" : literateClause"
    , ""
    , "/-- Attach structured literate metadata to a standard Lean declaration. -/"
    , "syntax \"literate_spec\" literateClause* command : command"
    , ""
    , "/-- Shorthand literate annotation taking a single English summary string. -/"
    , "syntax \"literate_spec\" str command : command"
    , ""
    , "macro_rules"
    , "  | `(literate_spec $[$_clauses:literateClause]* $decl:command) => `($decl)"
    , "  | `(literate_spec $_eng:str $decl:command) => `($decl)"
    ]

-- | Concise 4-step workflow guide for code-first readable specs in Lean 4.
literateAuthoringGuide :: Text
literateAuthoringGuide =
  T.unlines
    [ "# Code-First Literate Specifications — 4-Step Guide"
    , ""
    , "1. **State requirements in English first:**"
    , "   Add a `/-! ... -/` module abstract and `/-- @english: ... @spec: ... @req: ID -/`"
    , "   doc-spec comments above headline theorems before writing tactics."
    , ""
    , "2. **Verify iteratively and audit against cheating:**"
    , "   Run `fisher literate verify <path> --paranoid` (or `fisher forensics <path>`)"
    , "   to confirm top-to-bottom replayable checking with zero `sorry`, unexpected axioms,"
    , "   `native_decide`, or thin alias definitions."
    , ""
    , "3. **Refactor dense statements into readable combinators and macros in code:**"
    , "   Run `fisher literate init-macros <dir>` to scaffold `FisherLiterate.lean`,"
    , "   then replace dense raw theorem headers with domain combinators and `literate_spec`"
    , "   blocks (`english := ...`, `spec := ...`, `req := ...`) checked by Lean itself."
    , ""
    , "4. **Inspect and steer in `/read`:**"
    , "   Open the file in `/read`, sweep `Granularity` (`Abstract` · `Outline` · `Full`)"
    , "   and `Prosaicness` (`English` · `Spec` · `Lean`), and Cmd/Ctrl-click any block"
    , "   to ask grounded questions or launch a staged background agent edit."
    ]

-- | Scaffold @FisherLiterate.lean@ into an existing Lean 4 / Lake directory.
-- Refuses directories without @.lean@ files or @lakefile.*@, and never
-- overwrites an existing @FisherLiterate.lean@.
scaffoldLiterateMacros :: FilePath -> IO (Either Text FilePath)
scaffoldLiterateMacros dir = do
  exists <- doesDirectoryExist dir
  if not exists
    then pure (Left ("Target directory does not exist: " <> T.pack dir))
    else do
      canonDir <- canonicalizePath dir
      isLeanProj <- hasLeanProjectMarkers canonDir
      if not isLeanProj
        then
          pure
            ( Left
                ( "Directory does not appear to be a Lean 4 project (no .lean files or lakefile.toml/lakefile.lean found): "
                    <> T.pack canonDir
                )
            )
        else do
          let target = canonDir </> "FisherLiterate.lean"
          alreadyExists <- doesPathExist target
          if alreadyExists
            then pure (Left ("FisherLiterate.lean already exists at " <> T.pack target <> "; refusing to overwrite"))
            else do
              writeRes <-
                try (atomicWriteFile ".FisherLiterate_.tmp" target (TE.encodeUtf8 fisherLiterateMacroSource))
                  :: IO (Either IOException ())
              case writeRes of
                Left e -> pure (Left ("Could not write FisherLiterate.lean: " <> T.pack (show e)))
                Right () -> pure (Right target)

hasLeanProjectMarkers :: FilePath -> IO Bool
hasLeanProjectMarkers root = do
  hasToml <- doesFileExist (root </> "lakefile.toml")
  hasLake <- doesFileExist (root </> "lakefile.lean")
  if hasToml || hasLake
    then pure True
    else containsLeanFile root
  where
    containsLeanFile dir = do
      eEntries <- try (listDirectory dir) :: IO (Either IOException [FilePath])
      case eEntries of
        Left _ -> pure False
        Right entries -> checkEntries dir entries
    checkEntries _ [] = pure False
    checkEntries dir (x : xs)
      | "." `isPrefixOf` x || x == "lake-packages" || x == "node_modules" =
          checkEntries dir xs
      | takeExtension x == ".lean" = do
          isF <- doesFileExist (dir </> x)
          if isF then pure True else checkEntries dir xs
      | otherwise = do
          let p = dir </> x
          isSym <- either (const False) id <$> (try (pathIsSymbolicLink p) :: IO (Either IOException Bool))
          isDir <- doesDirectoryExist p
          found <- if isDir && not isSym then containsLeanFile p else pure False
          if found then pure True else checkEntries dir xs
    isPrefixOf pre str = take (length pre) str == pre
