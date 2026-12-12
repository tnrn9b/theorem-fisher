{-# LANGUAGE TemplateHaskell #-}

-- | Bundled 8-role seed demonstrations (@data/role-demos.yaml@) and
-- role-basis construction, persistence, and overlap diagnostics over
-- "Fisher.LLM.Embed" and "Fisher.Role.Subspace".
module Fisher.Learn.Bases
  ( -- * Seed YAML schema and bundled defaults
    SeedDemo (..)
  , RoleSeed (..)
  , SeedFile (..)
  , defaultSeedBytes
  , parseSeedYaml
    -- * Role-basis paths and builder
  , roleBasesDir
  , roleBasesPath
  , BuildReport (..)
  , buildAndSaveBases
  , loadBasesForModel
  , listInstalledBases
  ) where

import Control.Exception (IOException, displayException, try)
import Control.Monad (filterM, forM, when)
import Data.Aeson (FromJSON (..), (.!=), (.:), (.:?))
import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AT
import Data.ByteString (ByteString)
import Data.FileEmbed (embedFile, makeRelativeToProject)
import Data.List (sort, tails)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Time.Clock.POSIX (getPOSIXTime)
import qualified Data.Yaml as Y
import Numeric (showFFloat)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (takeExtension, (</>))

import Fisher.LLM.Embed
  ( BehaviorEncoder (..)
  , EmbedConfig (..)
  , embedBatch
  , formatBehaviorInput
  , modelSlug
  )
import Fisher.Role (Role, parseRoleName, roleName)
import Fisher.Role.Subspace
  ( Mat (..)
  , RoleBases (..)
  , Vec
  , buildRoleBasis
  , maxPrincipalCos
  , precomputeAll
  , readRoleBases
  , writeRoleBases
  )
import Fisher.Sha256 (sha256Hex)

-- | One behavioral demonstration entry in a role seed file.
data SeedDemo = SeedDemo
  { sdContext :: Text
  , sdHistory :: Text
  , sdOutput :: Text
  }
  deriving (Eq, Show)

instance FromJSON SeedDemo where
  parseJSON = \case
    A.String s -> requireNonEmpty s (SeedDemo "" "" s)
    A.Object o -> do
      ctx <- o .:? "context" .!= ""
      hist <- o .:? "history" .!= ""
      out <- o .: "output"
      requireNonEmpty out (SeedDemo ctx hist out)
    _ -> fail "expected demo object or string"
    where
      requireNonEmpty out val
        | T.null (T.strip out) = fail "demo output must be non-empty"
        | otherwise = pure val

-- | Seed specification for a single 'Role': its natural-language description
-- and its behavioral demonstrations.
data RoleSeed = RoleSeed
  { rsDescription :: Text
  , rsDemos :: [SeedDemo]
  }
  deriving (Eq, Show)

instance FromJSON RoleSeed where
  parseJSON = A.withObject "RoleSeed" $ \o -> do
    desc <- o .: "description"
    when (T.null (T.strip desc)) $
      fail "role description must be non-empty"
    demos <- o .: "demos"
    when (null demos) $
      fail "role demos must be non-empty"
    pure (RoleSeed desc demos)

-- | Parsed YAML seed document mapping roles to descriptions and demos.
data SeedFile = SeedFile
  { sfVersion :: Int
  , sfRoles :: Map Role RoleSeed
  }
  deriving (Eq, Show)

instance FromJSON SeedFile where
  parseJSON = A.withObject "SeedFile" $ \o -> do
    ver <- o .: "version"
    when (ver /= 1) $
      fail ("unsupported seed version " <> show ver <> " (expected 1)")
    rolesVal <- o .: "roles"
    roles <- parseRoleMap rolesVal
    when (Map.null roles) $
      fail "seed file must define at least one role"
    pure (SeedFile ver roles)

parseRoleMap :: A.Value -> AT.Parser (Map Role RoleSeed)
parseRoleMap = A.withObject "roles" $ \km -> do
  pairs <- forM (KM.toList km) $ \(k, v) -> do
    let kTxt = K.toText k
    role <- maybe (fail ("unknown role key: " <> T.unpack kTxt)) pure (parseRoleName kTxt)
    rs <- parseJSON v
    pure (role, rs)
  pure (Map.fromList pairs)

-- | Default 8-role Lean 4 proof-search and multi-agent seed file embedded at compile time.
defaultSeedBytes :: ByteString
defaultSeedBytes = $(makeRelativeToProject "data/role-demos.yaml" >>= embedFile)

-- | Parse and validate a role-seed YAML payload, rejecting unknown role keys,
-- unsupported versions, and empty demo outputs.
parseSeedYaml :: ByteString -> Either Text SeedFile
parseSeedYaml bs =
  case Y.decodeEither' bs of
    Left err -> Left (T.pack (Y.prettyPrintParseException err))
    Right sf -> Right sf

-- | Directory under @$FISHER_HOME@ where serialized role-basis JSON files live.
roleBasesDir :: FilePath -> FilePath
roleBasesDir home = home </> "fisher" </> "role-bases"

-- | Path to the serialized role-basis artifact for a given embedding model.
roleBasesPath :: FilePath -> Text -> FilePath
roleBasesPath home model = roleBasesDir home </> T.unpack (modelSlug model) <> ".json"

-- | Summary and overlap diagnostics produced by 'buildAndSaveBases'.
data BuildReport = BuildReport
  { brPath :: FilePath
  , brModel :: Text
  , brDim :: Int
  , brRanks :: Map Role Int
  , brWarnings :: [Text]
  }
  deriving (Eq, Show)

-- | Format role descriptions and demonstrations via role-free
-- 'formatBehaviorInput', embed them in batches, build each role's orthonormal
-- basis up to @basisRank@, validate 'precomputeAll' with @lambda@, flag pairs
-- with @maxPrincipalCos > 0.95@, and write the resulting 'RoleBases' JSON
-- atomically under 'roleBasesPath'.
buildAndSaveBases ::
  FilePath ->
  Int ->
  Double ->
  BehaviorEncoder ->
  ByteString ->
  IO (Either Text BuildReport)
buildAndSaveBases _ _ _ NoEncoder _ =
  pure (Left "no embedding encoder configured (set fisher.drift.embedding.url in config.yaml)")
buildAndSaveBases home basisRank lambda encoder@(HttpEncoder cfg _ _ _) seedBytes
  | basisRank <= 0 = pure (Left "buildRoleBasis: rank limit must be positive")
  | isNaN lambda || isInfinite lambda || lambda < 0.0 =
      pure (Left "precomputeAll: lambda must be finite and non-negative")
  | otherwise = case parseSeedYaml seedBytes of
      Left err -> pure (Left err)
      Right seed -> do
        let roleEntries =
              [ (role, formatRoleInputs rs)
              | (role, rs) <- Map.toAscList (sfRoles seed)
              ]
            allTexts = concatMap snd roleEntries
        embRes <- embedBatch encoder allTexts
        case embRes of
          Left err -> pure (Left err)
          Right Nothing ->
            pure (Left "no embedding encoder configured (set fisher.drift.embedding.url in config.yaml)")
          Right (Just allVecs) ->
            case assembleAndValidate basisRank lambda roleEntries allVecs of
              Left err -> pure (Left err)
              Right (basisMap, dim, ranks, warnings) -> do
                now <- realToFrac <$> getPOSIXTime
                let model = ecModel cfg
                    outPath = roleBasesPath home model
                    rb =
                      RoleBases
                        { rbVersion = 1
                        , rbModel = model
                        , rbDim = dim
                        , rbRank = maximum (0 : Map.elems ranks)
                        , rbSeedSha256 = sha256Hex seedBytes
                        , rbBuiltAt = now
                        , rbDemoCounts = Map.map (length . rsDemos) (sfRoles seed)
                        , rbBases = basisMap
                        }
                writeRes <- try @IOException (writeRoleBases outPath rb)
                case writeRes of
                  Left ioErr -> pure (Left (T.pack (displayException ioErr)))
                  Right () ->
                    pure $
                      Right
                        BuildReport
                          { brPath = outPath
                          , brModel = model
                          , brDim = dim
                          , brRanks = ranks
                          , brWarnings = warnings
                          }

formatRoleInputs :: RoleSeed -> [Text]
formatRoleInputs rs =
  formatBehaviorInput "" "" (rsDescription rs)
    : [formatBehaviorInput (sdContext d) (sdHistory d) (sdOutput d) | d <- rsDemos rs]

assembleAndValidate ::
  Int ->
  Double ->
  [(Role, [Text])] ->
  [Vec] ->
  Either Text (Map Role Mat, Int, Map Role Int, [Text])
assembleAndValidate basisRank lambda roleEntries allVecs = do
  grouped <-
    maybe
      (Left "embedding count mismatch while grouping role vectors")
      Right
      (splitGroups (map (length . snd) roleEntries) allVecs)
  basisPairs <- forM (zip (map fst roleEntries) grouped) $ \(role, vecs) -> do
    mat <- buildRoleBasis basisRank vecs
    pure (role, mat)
  let basisMap = Map.fromList basisPairs
  _ <- precomputeAll lambda basisMap
  dim <-
    maybe
      (Left "buildAndSaveBases: empty role bases map")
      (Right . mRows)
      (listToMaybe (Map.elems basisMap))
  let ranks = Map.map mCols basisMap
      warnings = collectOverlapWarnings basisMap
  Right (basisMap, dim, ranks, warnings)

splitGroups :: [Int] -> [a] -> Maybe [[a]]
splitGroups [] [] = Just []
splitGroups [] (_ : _) = Nothing
splitGroups (n : ns) xs
  | length chunk /= n = Nothing
  | otherwise = (chunk :) <$> splitGroups ns rest
  where
    (chunk, rest) = splitAt n xs

collectOverlapWarnings :: Map Role Mat -> [Text]
collectOverlapWarnings basisMap =
  [ "high subspace overlap between "
      <> roleName r1
      <> " and "
      <> roleName r2
      <> " (maxPrincipalCos="
      <> T.pack (showFFloat (Just 4) c "")
      <> ")"
  | (r1, u1) : rest <- tails (Map.toAscList basisMap)
  , (r2, u2) <- rest
  , let c = maxPrincipalCos u1 u2
  , c > 0.95
  ]

-- | Load the installed 'RoleBases' artifact for @model@, returning @Right Nothing@
-- when no file is installed at 'roleBasesPath'.
loadBasesForModel :: FilePath -> Text -> IO (Either Text (Maybe RoleBases))
loadBasesForModel home model = do
  let path = roleBasesPath home model
  exists <- doesFileExist path
  if not exists
    then pure (Right Nothing)
    else fmap Just <$> readRoleBases path

-- | List and decode all @*.json@ role-basis files under 'roleBasesDir'.
listInstalledBases :: FilePath -> IO [(FilePath, Either Text RoleBases)]
listInstalledBases home = do
  let dir = roleBasesDir home
  exists <- doesDirectoryExist dir
  if not exists
    then pure []
    else do
      entries <- sort <$> listDirectory dir
      let candidates = [dir </> f | f <- entries, takeExtension f == ".json"]
      files <- filterM doesFileExist candidates
      forM files $ \p -> do
        rb <- readRoleBases p
        pure (p, rb)
