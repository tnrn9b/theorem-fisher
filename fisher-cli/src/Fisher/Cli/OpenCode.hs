{-# LANGUAGE TemplateHaskell #-}

-- | @fisher opencode@: install, inspect, or uninstall the bundled
-- OpenCode integration (local @fisher-lean@ MCP server in @opencode.json@,
-- skills, and slash commands) and optionally configure
-- @fisher.autoformalize.backend: opencode@.
module Fisher.Cli.OpenCode
  ( OpenCodeCmd (..)
  , OpenCodeInstallOpts (..)
  , OpenCodeUninstallOpts (..)
  , opencodeParser
  , bundledPluginFiles
  , managedSkillNames
  , managedCommandFiles
  , defaultGlobalConfigDir
  , hasOpencodeFisherMcp
  , installOpenCodePlugin
  , uninstallOpenCodePlugin
  , opencodeStatusLines
  , opencodeMain
  ) where

import Control.Exception (IOException, catch)
import Control.Monad (filterM, forM)
import Data.Aeson (Value (..), eitherDecodeFileStrict, object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.FileEmbed (embedDir, makeRelativeToProject)
import Data.List (isPrefixOf)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Options.Applicative
  ( Parser
  , command
  , help
  , hsubparser
  , info
  , long
  , metavar
  , optional
  , progDesc
  , strOption
  , switch
  )
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , findExecutable
  , getCurrentDirectory
  , getHomeDirectory
  , removeDirectoryRecursive
  , removeFile
  )
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (stderr)

import Fisher.Config (loadConfigAt)
import Fisher.Config.Set (setConfigValueAt)
import Fisher.Paths (ensureFisherHome)
import Fisher.Workflow.Settings (backendName, resolveBackend)

data OpenCodeInstallOpts = OpenCodeInstallOpts
  { oioProject :: Bool
  , oioUseBackend :: Bool
  , oioDest :: Maybe FilePath
  }
  deriving (Eq, Show)

data OpenCodeUninstallOpts = OpenCodeUninstallOpts
  { ouoProject :: Bool
  , ouoDest :: Maybe FilePath
  }
  deriving (Eq, Show)

data OpenCodeCmd
  = OpenCodeStatus Bool (Maybe FilePath)
  | OpenCodeInstall OpenCodeInstallOpts
  | OpenCodeUninstall OpenCodeUninstallOpts
  deriving (Eq, Show)

opencodeParser :: Parser OpenCodeCmd
opencodeParser =
  hsubparser $
    command "status"
      ( info
          ( OpenCodeStatus
              <$> switch (long "project" <> help "Inspect project-local .opencode/ and ./opencode.json instead of ~/.config/opencode")
              <*> optional (strOption (long "dest" <> metavar "DIR" <> help "Custom OpenCode config directory (default: ~/.config/opencode)"))
          )
          (progDesc "Show OpenCode CLI, backend config, MCP registration, and installed skills/commands")
      )
      <> command "install"
        ( info
            ( OpenCodeInstall
                <$> ( OpenCodeInstallOpts
                        <$> switch (long "project" <> help "Install into current project (.opencode/ + ./opencode.json) instead of ~/.config/opencode")
                        <*> switch (long "use-backend" <> help "Also set fisher.autoformalize.backend = opencode in config.yaml")
                        <*> optional (strOption (long "dest" <> metavar "DIR" <> help "Custom OpenCode config directory (default: ~/.config/opencode)"))
                    )
            )
            (progDesc "Install Theorem Fisher skills, commands, and fisher-lean MCP config for OpenCode")
        )
      <> command "uninstall"
        ( info
            ( OpenCodeUninstall
                <$> ( OpenCodeUninstallOpts
                        <$> switch (long "project" <> help "Uninstall from current project (.opencode/ + ./opencode.json) instead of ~/.config/opencode")
                        <*> optional (strOption (long "dest" <> metavar "DIR" <> help "Custom OpenCode config directory (default: ~/.config/opencode)"))
                    )
            )
            (progDesc "Remove Theorem Fisher skills, commands, and fisher-lean MCP entry from OpenCode")
        )

-- | The bundled OpenCode assets embedded at compile time from
-- @opencode-plugin/theorem-fisher/@ so @fisher opencode install@ works
-- from any directory even when installed as a standalone binary.
bundledPluginFiles :: [(FilePath, ByteString)]
bundledPluginFiles = $(makeRelativeToProject "../opencode-plugin/theorem-fisher" >>= embedDir)

managedSkillNames :: [FilePath]
managedSkillNames =
  [ "lean-proof-forensics"
  , "fisher-proof-search"
  , "fisher-autoformalize"
  , "research-optimize"
  , "research-evidence"
  , "research-paper"
  , "research-gaps"
  , "research-verify"
  , "research-writeups"
  ]

managedCommandFiles :: [FilePath]
managedCommandFiles =
  [ "fisher-forensics.md"
  , "fisher-search.md"
  , "fisher-autoformalize.md"
  ]

defaultGlobalConfigDir :: FilePath -> FilePath
defaultGlobalConfigDir home = home </> ".config" </> "opencode"

resolveTargets :: FilePath -> FilePath -> Bool -> Maybe FilePath -> (FilePath, FilePath)
resolveTargets userHome cwd projectFlag mDest = case mDest of
  Just d -> (d, d </> "opencode.json")
  Nothing
    | projectFlag -> (cwd </> ".opencode", cwd </> "opencode.json")
    | otherwise ->
        let d = defaultGlobalConfigDir userHome
         in (d, d </> "opencode.json")

-- | Check whether @cfgPath@ contains an @mcp.fisher-lean@ entry.
hasOpencodeFisherMcp :: FilePath -> IO Bool
hasOpencodeFisherMcp cfgPath = do
  exists <- doesFileExist cfgPath
  if not exists
    then pure False
    else do
      decoded <- (eitherDecodeFileStrict cfgPath :: IO (Either String Value))
        `catch` \(_ :: IOException) -> pure (Left "read error")
      pure $ case decoded of
        Right (Object root)
          | Just (Object mcp) <- KM.lookup "mcp" root -> KM.member "fisher-lean" mcp
        _ -> False

fisherLeanMcpEntry :: Text -> Value
fisherLeanMcpEntry fisherCmd =
  object
    [ "type" .= ("local" :: Text)
    , "command" .= ([fisherCmd, "lean-mcp"] :: [Text])
    , "enabled" .= True
    ]

fisherResearchMcpEntry :: Text -> Value
fisherResearchMcpEntry fisherCmd =
  object
    [ "type" .= ("local" :: Text)
    , "command" .= ([fisherCmd, "research-mcp"] :: [Text])
    , "enabled" .= True
    ]

-- | Merge @mcp.fisher-lean@ into @cfgPath@ while preserving all existing
-- user settings (providers, models, permissions, and other MCP servers).
mergeOpencodeMcpConfig :: FilePath -> Text -> IO (Either Text ())
mergeOpencodeMcpConfig cfgPath fisherCmd = do
  exists <- doesFileExist cfgPath
  if not exists
    then do
      createDirectoryIfMissing True (takeDirectory cfgPath)
      let fresh =
            object
              [ "$schema" .= ("https://opencode.ai/config.json" :: Text)
              , "mcp"
                  .= object
                    [ "fisher-lean" .= fisherLeanMcpEntry fisherCmd
                    , "fisher-research" .= fisherResearchMcpEntry fisherCmd
                    ]
              ]
      BL.writeFile cfgPath (encodePretty fresh <> "\n")
      pure (Right ())
    else do
      decoded <- (eitherDecodeFileStrict cfgPath :: IO (Either String Value))
        `catch` \(e :: IOException) -> pure (Left (show e))
      case decoded of
        Left err ->
          pure . Left $
            "Could not parse existing "
              <> T.pack cfgPath
              <> " as strict JSON ("
              <> T.pack err
              <> "). Left untouched; add `\"fisher-lean\": {\"type\": \"local\", \"command\": [\""
              <> fisherCmd
              <> "\", \"lean-mcp\"], \"enabled\": true}` under `mcp` manually."
        Right (Object root) -> do
          let existingMcp = case KM.lookup "mcp" root of
                Just (Object m) -> m
                _ -> KM.empty
              mergedMcp =
                KM.insert "fisher-research" (fisherResearchMcpEntry fisherCmd) $
                  KM.insert "fisher-lean" (fisherLeanMcpEntry fisherCmd) existingMcp
              rootWithSchema =
                if KM.member "$schema" root
                  then root
                  else KM.insert "$schema" (String "https://opencode.ai/config.json") root
              updated = KM.insert "mcp" (Object mergedMcp) rootWithSchema
          BL.writeFile cfgPath (encodePretty (Object updated) <> "\n")
          pure (Right ())
        Right _ ->
          pure . Left $
            "Existing " <> T.pack cfgPath <> " is not a JSON object; left untouched."

-- | Install Theorem Fisher skills and commands under @assetsDir@ and merge
-- @mcp.fisher-lean@ into @cfgPath@.
installOpenCodePlugin :: FilePath -> FilePath -> Text -> IO (Either Text Int)
installOpenCodePlugin assetsDir cfgPath fisherCmd = do
  let assetFiles =
        [ (rel, bytes)
        | (rel, bytes) <- bundledPluginFiles
        , "skills/" `isPrefixOf` rel || "commands/" `isPrefixOf` rel
        ]
  createDirectoryIfMissing True assetsDir
  mapM_ writeAsset assetFiles
  mergeOpencodeMcpConfig cfgPath fisherCmd >>= \case
    Left err -> pure (Left err)
    Right () -> pure (Right (length assetFiles + 1))
  where
    writeAsset (rel, bytes) = do
      let outPath = assetsDir </> rel
      createDirectoryIfMissing True (takeDirectory outPath)
      BS.writeFile outPath bytes

-- | Remove Theorem Fisher skills and commands under @assetsDir@ and delete
-- only @mcp.fisher-lean@ from @cfgPath@, preserving all other user config.
uninstallOpenCodePlugin :: FilePath -> FilePath -> IO Bool
uninstallOpenCodePlugin assetsDir cfgPath = do
  removedSkills <- forM managedSkillNames $ \name -> do
    let d = assetsDir </> "skills" </> name
    ex <- doesDirectoryExist d
    if ex then removeDirectoryRecursive d >> pure True else pure False
  removedCmds <- forM managedCommandFiles $ \name -> do
    let f = assetsDir </> "commands" </> name
    ex <- doesFileExist f
    if ex then removeFile f >> pure True else pure False
  removedMcp <- removeMcpEntry cfgPath
  pure (or removedSkills || or removedCmds || removedMcp)
  where
    removeMcpEntry p = do
      ex <- doesFileExist p
      if not ex
        then pure False
        else do
          decoded <- (eitherDecodeFileStrict p :: IO (Either String Value))
            `catch` \(_ :: IOException) -> pure (Left "read error")
          case decoded of
            Right (Object root)
              | Just (Object mcp) <- KM.lookup "mcp" root
              , KM.member "fisher-lean" mcp || KM.member "fisher-research" mcp -> do
                  let mcp' = KM.delete "fisher-research" (KM.delete "fisher-lean" mcp)
                      root' =
                        if KM.null mcp'
                          then KM.delete "mcp" root
                          else KM.insert "mcp" (Object mcp') root
                  BL.writeFile p (encodePretty (Object root') <> "\n")
                  pure True
            _ -> pure False

opencodeStatusLines :: FilePath -> FilePath -> FilePath -> IO [Text]
opencodeStatusLines fisherHome assetsDir cfgPath = do
  mOc <- findExecutable "opencode"
  (cfg, _) <- loadConfigAt fisherHome
  let backendLine = case resolveBackend cfg [] of
        Right b -> backendName b
        Left e -> "invalid (" <> e <> ")"
  presentSkills <- filterM (\s -> doesFileExist (assetsDir </> "skills" </> s </> "SKILL.md")) managedSkillNames
  presentCmds <- filterM (\c -> doesFileExist (assetsDir </> "commands" </> c)) managedCommandFiles
  hasMcp <- hasOpencodeFisherMcp cfgPath
  let skillsTotal = length managedSkillNames
      cmdsTotal = length managedCommandFiles
      installed = not (null presentSkills) && hasMcp
  pure
    [ "=== Theorem Fisher <-> OpenCode Status ==="
    , "OpenCode CLI (opencode):     " <> maybe "not found on PATH" T.pack mOc
    , "Configured workflow backend: " <> backendLine
    , "Assets directory:            " <> T.pack assetsDir
    , "OpenCode config file:        " <> T.pack cfgPath
    , "Installed skills:            " <> T.pack (show (length presentSkills)) <> "/" <> T.pack (show skillsTotal)
    , "Installed slash commands:    " <> T.pack (show (length presentCmds)) <> "/" <> T.pack (show cmdsTotal)
    , "fisher-lean MCP config:      " <> if hasMcp then "present" else "missing"
    , "Integration installed:       " <> if installed then "yes" else "no (run: fisher opencode install)"
    ]

opencodeMain :: OpenCodeCmd -> IO ()
opencodeMain cmd = do
  userHome <- getHomeDirectory
  cwd <- getCurrentDirectory
  fisherHome <- ensureFisherHome
  case cmd of
    OpenCodeStatus projectFlag mDest -> do
      let (assetsDir, cfgPath) = resolveTargets userHome cwd projectFlag mDest
      opencodeStatusLines fisherHome assetsDir cfgPath >>= mapM_ TIO.putStrLn
    OpenCodeInstall opts -> do
      let (assetsDir, cfgPath) = resolveTargets userHome cwd (oioProject opts) (oioDest opts)
      mPathFisher <- findExecutable "fisher"
      fisherCmd <- case mPathFisher of
        Just _ -> pure "fisher"
        Nothing -> T.pack <$> (getExecutablePath >>= canonicalizePath)
      installOpenCodePlugin assetsDir cfgPath fisherCmd >>= \case
        Left err -> TIO.hPutStrLn stderr err >> exitWith (ExitFailure 1)
        Right count -> do
          TIO.putStrLn ("Installed theorem-fisher OpenCode integration (" <> T.pack (show count) <> " items) into " <> T.pack assetsDir)
          TIO.putStrLn ("Merged MCP server `fisher-lean` into " <> T.pack cfgPath <> " (command: [\"" <> fisherCmd <> "\", \"lean-mcp\"])")
      if oioUseBackend opts
        then
          setConfigValueAt fisherHome "fisher.autoformalize.backend" "opencode" >>= \case
            Right line -> TIO.putStrLn line
            Left e -> TIO.hPutStrLn stderr e >> exitWith (ExitFailure 1)
        else TIO.putStrLn "Tip: run `fisher config set fisher.autoformalize.backend opencode` (or pass --use-backend) to run workflows on `opencode`."
    OpenCodeUninstall opts -> do
      let (assetsDir, cfgPath) = resolveTargets userHome cwd (ouoProject opts) (ouoDest opts)
      removed <- uninstallOpenCodePlugin assetsDir cfgPath
      if removed
        then TIO.putStrLn ("Removed theorem-fisher OpenCode integration from " <> T.pack assetsDir <> " and " <> T.pack cfgPath)
        else TIO.putStrLn ("No theorem-fisher OpenCode integration found in " <> T.pack assetsDir)
