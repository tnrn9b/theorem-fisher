{-# LANGUAGE TemplateHaskell #-}

-- | @fisher antigravity@: install, inspect, or uninstall the bundled
-- Google Antigravity plugin (@theorem-fisher@) and optionally configure
-- @fisher.autoformalize.backend: antigravity@.
module Fisher.Cli.Antigravity
  ( AntigravityCmd (..)
  , antigravityParser
  , bundledPluginFiles
  , defaultPluginDest
  , installAntigravityPlugin
  , uninstallAntigravityPlugin
  , antigravityStatusLines
  , antigravityMain
  ) where

import Data.Aeson (encode, object, (.=))
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.FileEmbed (embedDir, makeRelativeToProject)
import Data.Maybe (fromMaybe)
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
  , getHomeDirectory
  , removeDirectoryRecursive
  )
import System.Environment (getExecutablePath)
import System.Exit (ExitCode (..), exitWith)
import System.FilePath (takeDirectory, (</>))
import System.IO (stderr)

import Fisher.Config (loadConfigAt)
import Fisher.Config.Set (setConfigValueAt)
import Fisher.Paths (ensureFisherHome)
import Fisher.Workflow.Settings (backendName, resolveBackend)

data AntigravityCmd
  = AgyStatus (Maybe FilePath)
  | AgyInstall Bool (Maybe FilePath)
  | AgyUninstall (Maybe FilePath)
  deriving (Eq, Show)

antigravityParser :: Parser AntigravityCmd
antigravityParser =
  hsubparser $
    command "status"
      ( info
          (AgyStatus <$> optional (strOption (long "dest" <> metavar "DIR" <> help "Plugin directory (default: ~/.gemini/config/plugins/theorem-fisher)")))
          (progDesc "Show Antigravity CLI, backend config, and theorem-fisher plugin status")
      )
      <> command "install"
        ( info
            ( AgyInstall
                <$> switch (long "use-backend" <> help "Also set fisher.autoformalize.backend = antigravity in config.yaml")
                <*> optional (strOption (long "dest" <> metavar "DIR" <> help "Plugin directory (default: ~/.gemini/config/plugins/theorem-fisher)"))
            )
            (progDesc "Install the bundled theorem-fisher Antigravity plugin (MCP server, rules, and skills)")
        )
      <> command "uninstall"
        ( info
            (AgyUninstall <$> optional (strOption (long "dest" <> metavar "DIR" <> help "Plugin directory (default: ~/.gemini/config/plugins/theorem-fisher)")))
            (progDesc "Remove the installed theorem-fisher Antigravity plugin")
        )

-- | The bundled Antigravity plugin tree embedded at compile time from
-- @antigravity-plugin/theorem-fisher/@ so @fisher antigravity install@ works
-- from any directory even when installed as a standalone binary.
bundledPluginFiles :: [(FilePath, ByteString)]
bundledPluginFiles = $(makeRelativeToProject "../antigravity-plugin/theorem-fisher" >>= embedDir)

defaultPluginDest :: FilePath -> FilePath
defaultPluginDest home = home </> ".gemini" </> "config" </> "plugins" </> "theorem-fisher"

-- | Write the bundled plugin into @dest@, rendering @mcp_config.json@ to
-- point at @fisherCmd@ (either @"fisher"@ or an absolute executable path).
installAntigravityPlugin :: FilePath -> Text -> IO Int
installAntigravityPlugin dest fisherCmd = do
  createDirectoryIfMissing True dest
  mapM_ writeOne bundledPluginFiles
  pure (length bundledPluginFiles)
  where
    mcpBytes =
      BL.toStrict $
        encode
          ( object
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
          )
    writeOne (rel, bytes) = do
      let outPath = dest </> rel
      createDirectoryIfMissing True (takeDirectory outPath)
      if rel == "mcp_config.json"
        then BS.writeFile outPath (mcpBytes <> "\n")
        else BS.writeFile outPath bytes

uninstallAntigravityPlugin :: FilePath -> IO Bool
uninstallAntigravityPlugin dest = do
  exists <- doesDirectoryExist dest
  if exists
    then removeDirectoryRecursive dest >> pure True
    else pure False

antigravityStatusLines :: FilePath -> FilePath -> IO [Text]
antigravityStatusLines fisherHome dest = do
  mAgy <- findExecutable "agy"
  (cfg, _) <- loadConfigAt fisherHome
  let backendLine = case resolveBackend cfg [] of
        Right b -> backendName b
        Left e -> "invalid (" <> e <> ")"
  hasPlugin <- doesFileExist (dest </> "plugin.json")
  hasMcp <- doesFileExist (dest </> "mcp_config.json")
  pure
    [ "=== Theorem Fisher ↔ Antigravity Status ==="
    , "Antigravity CLI (agy):     " <> maybe "not found on PATH" T.pack mAgy
    , "Configured workflow backend: " <> backendLine
    , "Plugin directory:          " <> T.pack dest
    , "Plugin installed:          " <> if hasPlugin then "yes" else "no (run: fisher antigravity install)"
    , "fisher-lean MCP config:    " <> if hasMcp then "present" else "missing"
    ]

antigravityMain :: AntigravityCmd -> IO ()
antigravityMain cmd = do
  userHome <- getHomeDirectory
  fisherHome <- ensureFisherHome
  case cmd of
    AgyStatus mDest -> do
      let dest = fromMaybe (defaultPluginDest userHome) mDest
      antigravityStatusLines fisherHome dest >>= mapM_ TIO.putStrLn
    AgyInstall useBackend mDest -> do
      let dest = fromMaybe (defaultPluginDest userHome) mDest
      mPathFisher <- findExecutable "fisher"
      fisherCmd <- case mPathFisher of
        Just _ -> pure "fisher"
        Nothing -> T.pack <$> (getExecutablePath >>= canonicalizePath)
      count <- installAntigravityPlugin dest fisherCmd
      TIO.putStrLn ("Installed theorem-fisher Antigravity plugin (" <> T.pack (show count) <> " files) to " <> T.pack dest)
      TIO.putStrLn ("MCP server `fisher-lean` configured with command: " <> fisherCmd <> " lean-mcp")
      if useBackend
        then
          setConfigValueAt fisherHome "fisher.autoformalize.backend" "antigravity" >>= \case
            Right line -> TIO.putStrLn line
            Left e -> TIO.hPutStrLn stderr e >> exitWith (ExitFailure 1)
        else TIO.putStrLn "Tip: run `fisher config set fisher.autoformalize.backend antigravity` (or pass --use-backend) to run workflows on `agy`."
    AgyUninstall mDest -> do
      let dest = fromMaybe (defaultPluginDest userHome) mDest
      removed <- uninstallAntigravityPlugin dest
      if removed
        then TIO.putStrLn ("Removed theorem-fisher Antigravity plugin at " <> T.pack dest)
        else TIO.putStrLn ("No plugin installed at " <> T.pack dest)
