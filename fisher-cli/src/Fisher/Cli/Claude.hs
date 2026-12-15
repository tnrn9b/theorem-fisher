{-# LANGUAGE TemplateHaskell #-}

-- | @fisher claude@: stage, register, inspect, or uninstall the bundled
-- Claude Code plugin (@theorem-fisher@) and optionally configure
-- @fisher.autoformalize.backend: claude-code@.
module Fisher.Cli.Claude
  ( ClaudeCmd (..)
  , ClaudeInstallOpts (..)
  , ClaudeUninstallOpts (..)
  , claudeMarketplaceName
  , claudePluginName
  , claudePluginId
  , claudeParser
  , bundledPluginFiles
  , defaultMarketplaceDir
  , stageClaudeMarketplace
  , removeStagedMarketplace
  , findInstalledClaudePlugin
  , claudeStatusLines
  , claudeMain
  ) where

import Control.Exception (IOException, catch)
import Data.Aeson (Value (..), eitherDecodeFileStrict, object, (.=))
import Data.Aeson.Encode.Pretty (encodePretty)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.FileEmbed (embedDir, embedFile, makeRelativeToProject)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Vector as V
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
  , strOption
  , switch
  , value
  )
import System.Directory
  ( canonicalizePath
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , findExecutable
  , getHomeDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (stderr)
import System.Process (readProcessWithExitCode)

import Fisher.Config (loadConfigAt)
import Fisher.Config.Set (setConfigValueAt)
import Fisher.Paths (ensureFisherHome)
import Fisher.Workflow.Settings (backendName, resolveBackend)

claudeMarketplaceName :: Text
claudeMarketplaceName = "theorem-fisher"

claudePluginName :: Text
claudePluginName = "theorem-fisher"

claudePluginId :: Text
claudePluginId = claudePluginName <> "@" <> claudeMarketplaceName

data ClaudeInstallOpts = ClaudeInstallOpts
  { cioScope :: Text
  , cioUseBackend :: Bool
  , cioDest :: Maybe FilePath
  , cioNoRegister :: Bool
  }
  deriving (Eq, Show)

data ClaudeUninstallOpts = ClaudeUninstallOpts
  { cuoScope :: Text
  , cuoDest :: Maybe FilePath
  , cuoNoRegister :: Bool
  }
  deriving (Eq, Show)

data ClaudeCmd
  = ClaudeStatus (Maybe FilePath)
  | ClaudeInstall ClaudeInstallOpts
  | ClaudeUninstall ClaudeUninstallOpts
  deriving (Eq, Show)

parseScope :: String -> Either String Text
parseScope raw =
  case T.toLower (T.strip (T.pack raw)) of
    "user" -> Right "user"
    "project" -> Right "project"
    "local" -> Right "local"
    other -> Left ("Invalid Claude plugin scope: " <> T.unpack other <> " (expected user, project, or local)")

scopeOption :: Parser Text
scopeOption =
  option
    (eitherReader parseScope)
    ( long "scope"
        <> short 's'
        <> metavar "SCOPE"
        <> value "user"
        <> help "Claude Code installation scope: user, project, or local (default: user)"
    )

claudeParser :: Parser ClaudeCmd
claudeParser =
  hsubparser $
    command "status"
      ( info
          (ClaudeStatus <$> optional (strOption (long "dest" <> metavar "DIR" <> help "Staged marketplace directory (default: <FISHER_HOME>/claude-marketplace)")))
          (progDesc "Show Claude Code CLI, backend config, and theorem-fisher plugin status")
      )
      <> command "install"
        ( info
            ( ClaudeInstall
                <$> ( ClaudeInstallOpts
                        <$> scopeOption
                        <*> switch (long "use-backend" <> help "Also set fisher.autoformalize.backend = claude-code in config.yaml")
                        <*> optional (strOption (long "dest" <> metavar "DIR" <> help "Staged marketplace directory (default: <FISHER_HOME>/claude-marketplace)"))
                        <*> switch (long "no-register" <> help "Stage the local marketplace and plugin files without running `claude plugin`")
                    )
            )
            (progDesc "Stage and install the bundled theorem-fisher Claude Code plugin (MCP server, skills, and slash commands)")
        )
      <> command "uninstall"
        ( info
            ( ClaudeUninstall
                <$> ( ClaudeUninstallOpts
                        <$> scopeOption
                        <*> optional (strOption (long "dest" <> metavar "DIR" <> help "Staged marketplace directory (default: <FISHER_HOME>/claude-marketplace)"))
                        <*> switch (long "no-register" <> help "Remove staged files without running `claude plugin uninstall`")
                    )
            )
            (progDesc "Uninstall the theorem-fisher Claude Code plugin and remove staged files")
        )

-- | The bundled Claude Code plugin tree embedded at compile time from
-- @claude-plugin/theorem-fisher/@ so @fisher claude install@ works from any
-- directory even when installed as a standalone binary. Note that
-- 'embedDir' skips dot-prefixed entries, so @.claude-plugin/plugin.json@
-- and @.mcp.json@ are embedded explicitly via 'embedFile'.
bundledPluginFiles :: [(FilePath, ByteString)]
bundledPluginFiles =
  [ (".claude-plugin/plugin.json", $(makeRelativeToProject "../claude-plugin/theorem-fisher/.claude-plugin/plugin.json" >>= embedFile))
  , (".mcp.json", $(makeRelativeToProject "../claude-plugin/theorem-fisher/.mcp.json" >>= embedFile))
  ]
    <> filter
      (\(p, _) -> p /= ".claude-plugin/plugin.json" && p /= ".mcp.json")
      $(makeRelativeToProject "../claude-plugin/theorem-fisher" >>= embedDir)

defaultMarketplaceDir :: FilePath -> FilePath
defaultMarketplaceDir fisherHome = fisherHome </> "claude-marketplace"

-- | Write a self-contained Claude Code marketplace at @dest@ with
-- @.claude-plugin/marketplace.json@ pointing to @./theorem-fisher@ and
-- @theorem-fisher/.mcp.json@ configured to invoke @fisherCmd lean-mcp@.
stageClaudeMarketplace :: FilePath -> Text -> IO Int
stageClaudeMarketplace dest fisherCmd = do
  let marketManifestPath = dest </> ".claude-plugin" </> "marketplace.json"
      pluginDir = dest </> T.unpack claudePluginName
  createDirectoryIfMissing True (takeDirectory marketManifestPath)
  BS.writeFile marketManifestPath (marketplaceBytes <> "\n")
  createDirectoryIfMissing True pluginDir
  mapM_ (writeOne pluginDir) bundledPluginFiles
  pure (length bundledPluginFiles + 1)
  where
    marketplaceBytes =
      BL.toStrict $
        encodePretty $
          object
            [ "name" .= claudeMarketplaceName
            , "owner" .= object ["name" .= ("Tom Reynolds" :: Text)]
            , "metadata"
                .= object
                  [ "description" .= ("Theorem Fisher plugin for Claude Code: Lean 4, Rocq, and Isabelle theorem proving, parallel proof-search swarms, offline proof forensics, and autoformalization." :: Text)
                  , "version" .= ("0.2.0" :: Text)
                  ]
            , "plugins"
                .= [ object
                       [ "name" .= claudePluginName
                       , "source" .= ("./" <> claudePluginName)
                       , "description" .= ("Lean 4, Rocq, and Isabelle theorem proving, parallel proof-search swarms, proof forensics, and autoformalization powered by Theorem Fisher." :: Text)
                       ]
                   ]
            ]
    mcpBytes =
      BL.toStrict $
        encodePretty $
          object
            [ "mcpServers"
                .= object
                  [ "fisher-lean"
                      .= object
                        [ "command" .= fisherCmd
                        , "args" .= (["lean-mcp"] :: [Text])
                        ]
                  , "fisher-research"
                      .= object
                        [ "command" .= fisherCmd
                        , "args" .= (["research-mcp"] :: [Text])
                        ]
                  ]
            ]
    writeOne pluginDir (rel, bytes) = do
      let outPath = pluginDir </> rel
      createDirectoryIfMissing True (takeDirectory outPath)
      if rel == ".mcp.json"
        then BS.writeFile outPath (mcpBytes <> "\n")
        else BS.writeFile outPath bytes

removeStagedMarketplace :: FilePath -> IO Bool
removeStagedMarketplace dest = do
  exists <- doesDirectoryExist dest
  if exists
    then removeDirectoryRecursive dest >> pure True
    else pure False

-- | Look up an installed @theorem-fisher@ plugin in Claude Code's
-- @~/.claude/plugins/installed_plugins.json@, returning its install path
-- when present on disk (or the recorded path if present).
findInstalledClaudePlugin :: FilePath -> IO (Maybe FilePath)
findInstalledClaudePlugin userHome = do
  let regPath = userHome </> ".claude" </> "plugins" </> "installed_plugins.json"
  exists <- doesFileExist regPath
  if not exists
    then pure Nothing
    else do
      decoded <- (eitherDecodeFileStrict regPath :: IO (Either String Value))
        `catch` \(_ :: IOException) -> pure (Left "read error")
      case decoded of
        Right (Object root)
          | Just (Object plugins) <- KM.lookup "plugins" root ->
              pickMatch
                [ val
                | (k, val) <- KM.toList plugins
                , let kt = K.toText k
                , kt == claudePluginId || kt == claudePluginName || (claudePluginName <> "@") `T.isPrefixOf` kt
                ]
        _ -> pure Nothing
  where
    pickMatch [] = pure Nothing
    pickMatch (v : vs) = do
      let entries = case v of
            Array arr -> [o | Object o <- V.toList arr]
            Object o -> [o]
            _ -> []
      mPath <- firstExisting entries
      case mPath of
        Just p -> pure (Just p)
        Nothing -> pickMatch vs

    firstExisting [] = pure Nothing
    firstExisting (o : os) =
      case KM.lookup "installPath" o of
        Just (String p) | not (T.null p) -> do
          let fp = T.unpack p
          ok <- doesPathExist fp
          if ok then pure (Just fp) else firstExisting os
        _ -> firstExisting os

claudeStatusLines :: FilePath -> FilePath -> FilePath -> IO [Text]
claudeStatusLines userHome fisherHome dest = do
  mClaude <- findExecutable "claude"
  (cfg, _) <- loadConfigAt fisherHome
  let backendLine = case resolveBackend cfg [] of
        Right b -> backendName b
        Left e -> "invalid (" <> e <> ")"
      pluginDir = dest </> T.unpack claudePluginName
  hasMarket <- doesFileExist (dest </> ".claude-plugin" </> "marketplace.json")
  hasPlugin <- doesFileExist (pluginDir </> ".claude-plugin" </> "plugin.json")
  hasMcp <- doesFileExist (pluginDir </> ".mcp.json")
  mInstalled <- findInstalledClaudePlugin userHome
  pure
    [ "=== Theorem Fisher <-> Claude Code Status ==="
    , "Claude Code CLI (claude):    " <> maybe "not found on PATH" T.pack mClaude
    , "Configured workflow backend: " <> backendLine
    , "Staged marketplace dir:      " <> T.pack dest
    , "Staged plugin files:         " <> if hasMarket && hasPlugin then "yes" else "no (run: fisher claude install)"
    , "fisher-lean MCP config:      " <> if hasMcp then "present" else "missing"
    , "Claude plugin installed:     "
        <> case mInstalled of
          Just p -> "yes (" <> T.pack p <> ")"
          Nothing -> "no (run: fisher claude install)"
    ]

runClaudeCli :: FilePath -> [String] -> IO (ExitCode, Text)
runClaudeCli claudeExe args = do
  (code, out, err) <-
    readProcessWithExitCode claudeExe args ""
      `catch` \(e :: IOException) -> pure (ExitFailure 1, "", show e)
  let combined = T.strip (T.pack out <> (if null err then "" else "\n" <> T.pack err))
  pure (code, combined)

alreadyRegisteredMsg :: Text -> Bool
alreadyRegisteredMsg t =
  let low = T.toLower t
   in "already" `T.isInfixOf` low

claudeMain :: ClaudeCmd -> IO ()
claudeMain cmd = do
  userHome <- getHomeDirectory
  fisherHome <- ensureFisherHome
  case cmd of
    ClaudeStatus mDest -> do
      let dest = fromMaybe (defaultMarketplaceDir fisherHome) mDest
      claudeStatusLines userHome fisherHome dest >>= mapM_ TIO.putStrLn
    ClaudeInstall opts -> do
      let dest = fromMaybe (defaultMarketplaceDir fisherHome) (cioDest opts)
      mPathFisher <- findExecutable "fisher"
      fisherCmd <- case mPathFisher of
        Just _ -> pure "fisher"
        Nothing -> T.pack <$> (getExecutablePath >>= canonicalizePath)
      count <- stageClaudeMarketplace dest fisherCmd
      canonDest <- canonicalizePath dest
      TIO.putStrLn ("Staged theorem-fisher Claude Code plugin (" <> T.pack (show count) <> " files) to " <> T.pack canonDest)
      TIO.putStrLn ("MCP server `fisher-lean` configured with command: " <> fisherCmd <> " lean-mcp")
      if cioNoRegister opts
        then
          TIO.putStrLn
            ( "Skipped Claude Code registration (--no-register). Register manually with:\n"
                <> "  claude plugin marketplace add "
                <> T.pack canonDest
                <> "\n"
                <> "  claude plugin install "
                <> claudePluginId
                <> " --scope "
                <> cioScope opts
            )
        else do
          mClaude <- findExecutable "claude"
          case mClaude of
            Nothing ->
              TIO.putStrLn
                ( "Note: `claude` CLI not found on PATH; files were staged only. Once Claude Code is installed, run:\n"
                    <> "  claude plugin marketplace add "
                    <> T.pack canonDest
                    <> "\n"
                    <> "  claude plugin install "
                    <> claudePluginId
                    <> " --scope "
                    <> cioScope opts
                )
            Just claudeExe -> do
              (mCode, mOut) <- runClaudeCli claudeExe ["plugin", "marketplace", "add", canonDest]
              case mCode of
                ExitSuccess -> pure ()
                ExitFailure _
                  | alreadyRegisteredMsg mOut -> do
                      -- Refresh the local marketplace entry so it points at our staged dir.
                      _ <- runClaudeCli claudeExe ["plugin", "marketplace", "remove", T.unpack claudeMarketplaceName]
                      (mCode2, mOut2) <- runClaudeCli claudeExe ["plugin", "marketplace", "add", canonDest]
                      case mCode2 of
                        ExitSuccess -> pure ()
                        ExitFailure _ -> do
                          TIO.hPutStrLn stderr ("Failed to register Claude Code marketplace: " <> mOut2)
                          exitWith (ExitFailure 1)
                  | otherwise -> do
                      TIO.hPutStrLn stderr ("Failed to register Claude Code marketplace: " <> mOut)
                      exitWith (ExitFailure 1)
              (iCode, iOut) <- runClaudeCli claudeExe ["plugin", "install", T.unpack claudePluginId, "--scope", T.unpack (cioScope opts)]
              case iCode of
                ExitSuccess ->
                  TIO.putStrLn ("Installed " <> claudePluginId <> " in Claude Code (scope: " <> cioScope opts <> ").")
                ExitFailure _
                  | alreadyRegisteredMsg iOut ->
                      TIO.putStrLn (claudePluginId <> " is already installed in Claude Code (scope: " <> cioScope opts <> ").")
                  | otherwise -> do
                      TIO.hPutStrLn stderr ("Failed to install Claude Code plugin: " <> iOut)
                      exitWith (ExitFailure 1)
      if cioUseBackend opts
        then
          setConfigValueAt fisherHome "fisher.autoformalize.backend" "claude-code" >>= \case
            Right line -> TIO.putStrLn line
            Left e -> TIO.hPutStrLn stderr e >> exitWith (ExitFailure 1)
        else
          whenNotClaudeBackend fisherHome $
            TIO.putStrLn "Tip: run `fisher config set fisher.autoformalize.backend claude-code` (or pass --use-backend) to run managed workflows on `claude`."
    ClaudeUninstall opts -> do
      let dest = fromMaybe (defaultMarketplaceDir fisherHome) (cuoDest opts)
      unregistered <-
        if cuoNoRegister opts
          then pure False
          else
            findExecutable "claude" >>= \case
              Nothing -> pure False
              Just claudeExe -> do
                (uCode, _) <- runClaudeCli claudeExe ["plugin", "uninstall", T.unpack claudePluginId, "--scope", T.unpack (cuoScope opts)]
                (mCode, _) <- runClaudeCli claudeExe ["plugin", "marketplace", "remove", T.unpack claudeMarketplaceName]
                pure (uCode == ExitSuccess || mCode == ExitSuccess)
      removed <- removeStagedMarketplace dest
      case (unregistered, removed) of
        (True, True) ->
          TIO.putStrLn ("Uninstalled " <> claudePluginId <> " from Claude Code and removed staged files at " <> T.pack dest)
        (True, False) ->
          TIO.putStrLn ("Uninstalled " <> claudePluginId <> " from Claude Code.")
        (False, True) ->
          TIO.putStrLn ("Removed staged Claude Code plugin files at " <> T.pack dest)
        (False, False) ->
          TIO.putStrLn ("No theorem-fisher Claude Code plugin installed or staged at " <> T.pack dest)
  where
    whenNotClaudeBackend fh action = do
      (cfg, _) <- loadConfigAt fh
      case resolveBackend cfg [] of
        Right b | backendName b == "claude-code" -> pure ()
        _ -> action
