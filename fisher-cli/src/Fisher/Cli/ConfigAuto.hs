-- | @fisher config auto [GOAL...]@: ask the configured model to inspect a
-- strictly redacted environment snapshot, propose schema-validated safe
-- @config.yaml@ updates, display a clear before -> after diff, and apply
-- approved changes atomically.
module Fisher.Cli.ConfigAuto
  ( AutoOpts (..)
  , defaultAutoOpts
  , autoOptsParser
  , parseAutoArgs
  , AutoEnv (..)
  , runConfigAuto
  , configAutoCli
  ) where

import Control.Exception (IOException, SomeException, displayException, try)
import Data.Aeson (Value (..))
import qualified Data.Aeson as A
import qualified Data.ByteString.Lazy as BL
import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import Options.Applicative
  ( Parser
  , ParserResult (..)
  , defaultPrefs
  , execParserPure
  , help
  , info
  , long
  , many
  , metavar
  , optional
  , renderFailure
  , short
  , strArgument
  , strOption
  , switch
  )
import System.Directory (findExecutable, getHomeDirectory)
import System.Exit (ExitCode (..), exitWith)
import System.IO (hFlush, hIsTerminalDevice, stderr, stdin, stdout)

import Fisher.Cli.LakeRun (askOn)
import Fisher.Cli.Session (cliSession)
import Fisher.Config (getPath, loadConfigAt)
import Fisher.Config.Auto
  ( AutoProposal (..)
  , ProposedChange (..)
  , autoConfigResponseSchema
  , buildAutoPrompt
  , buildAutoSnapshot
  , errorToJson
  , parseAndValidateProposal
  , proposalToJson
  , renderProposalLines
  )
import Fisher.Config.Set (applyConfigPatchesAt)
import Fisher.LLM.Auth.Env (loadDotenvIntoSys)
import Fisher.LLM.Auth.Error (formatRuntimeProviderError)
import Fisher.LLM.Auth.Resolve (RuntimeRequest (..), defaultRuntimeRequest, resolveRuntimeProvider)
import Fisher.LLM.Client (CallResult (..), callModel)
import Fisher.LLM.Errors (errorClass, errorText)
import Fisher.LLM.Http (Runtime, Transport, systemRuntime, tlsTransport)
import Fisher.LLM.Normalize (Outcome (..))
import Fisher.LLM.Prepare (PrepareInput (..), prepareMessages)
import Fisher.LLM.Sys (Sys (..))
import Fisher.LLM.SysIO (newSysIO)
import Fisher.LLM.Types (ApiMode (..), Env (..), Settings (..), apiModeName, defaultSettings, parseApiMode)
import Fisher.Paths (configPathIn, ensureFisherHome)
import Fisher.ProjectCommand (activeProjectSummary)
import Fisher.Py.Value (PyVal (..), get, obj, pyStrOf, str)

-- | Parsed CLI options for @fisher config auto@.
data AutoOpts = AutoOpts
  { aoGoal :: Maybe Text
  , aoDryRun :: Bool
  , aoYes :: Bool
  , aoJson :: Bool
  , aoModel :: Maybe Text
  , aoProvider :: Maybe Text
  }
  deriving (Eq, Show)

defaultAutoOpts :: AutoOpts
defaultAutoOpts =
  AutoOpts
    { aoGoal = Nothing
    , aoDryRun = False
    , aoYes = False
    , aoJson = False
    , aoModel = Nothing
    , aoProvider = Nothing
    }

-- | @optparse-applicative@ parser for @fisher config auto@.
autoOptsParser :: Parser AutoOpts
autoOptsParser =
  mkOpts
    <$> switch (long "dry-run" <> help "Preview proposed changes without writing config.yaml")
    <*> switch (long "yes" <> short 'y' <> help "Apply proposed changes without prompting")
    <*> switch (long "json" <> help "Emit machine-readable JSON on stdout (dry-run unless --yes is also set)")
    <*> optional (strOption (long "model" <> short 'm' <> metavar "MODEL" <> help "Override the model used to generate recommendations"))
    <*> optional (strOption (long "provider" <> short 'p' <> metavar "PROVIDER" <> help "Override the provider used to generate recommendations"))
    <*> many (strArgument (metavar "GOAL..." <> help "Optional goal or workload description"))
  where
    mkOpts :: Bool -> Bool -> Bool -> Maybe Text -> Maybe Text -> [Text] -> AutoOpts
    mkOpts dryRun yes jsonOut model prov goalWords =
      let cleaned = filter (not . T.null) (map T.strip goalWords)
       in AutoOpts
            { aoGoal = if null cleaned then Nothing else Just (T.unwords cleaned)
            , aoDryRun = dryRun
            , aoYes = yes
            , aoJson = jsonOut
            , aoModel = nonEmptyText model
            , aoProvider = nonEmptyText prov
            }

-- | Pure argument parser for @fisher config auto@, backed by 'autoOptsParser'.
parseAutoArgs :: [Text] -> Either Text AutoOpts
parseAutoArgs args =
  case execParserPure defaultPrefs (info autoOptsParser mempty) (map T.unpack args) of
    Success opts -> Right opts
    Failure f ->
      let (msg, _) = renderFailure f "fisher config auto"
       in Left (T.pack msg)
    CompletionInvoked _ -> Left "Shell completion is not supported here."

-- | Injectable I/O environment for 'runConfigAuto' so tests run 100% offline.
data AutoEnv = AutoEnv
  { aeSys :: Sys
  , aeRuntime :: Runtime
  , aeTransport :: IO Transport
  , aeHome :: FilePath
  , aeProvers :: IO [Text]
  , aeProject :: IO (Maybe Text)
  , aeInteractive :: IO Bool
  , aeConfirm :: Text -> IO Bool
  , aeOut :: Text -> IO ()
  , aeErr :: Text -> IO ()
  }

-- | Execute @fisher config auto@ end-to-end and return the process exit code.
runConfigAuto :: AutoEnv -> AutoOpts -> IO Int
runConfigAuto env opts = do
  dotenvRes <- try @IOException (loadDotenvIntoSys (aeSys env))
  case dotenvRes of
    Left e -> failWith ("Failed to load .env: " <> T.pack (displayException e)) []
    Right () -> do
      let silentSys = (aeSys env) {sysOut = const (pure ())}
      rtRes <- try @SomeException (resolveRuntimeProvider silentSys defaultRuntimeRequest {rrRequested = aoProvider opts})
      case rtRes of
        Left e ->
          failWith ("Could not resolve a provider: " <> formatRuntimeProviderError e) []
        Right resolved -> do
          cfgRes <- try @IOException (loadConfigAt (aeHome env))
          case cfgRes of
            Left e ->
              failWith ("Failed to load configuration: " <> T.pack (displayException e)) []
            Right (mergedCfg, _) -> do
              let field k = maybe "" pyStrOf (get k resolved)
                  provider = field "provider"
                  baseUrl = field "base_url"
                  apiKey = field "api_key"
                  mode = fromMaybe ChatCompletions (parseApiMode (field "api_mode"))
                  model = resolveModel mergedCfg (aoModel opts)
              provers <- aeProvers env
              activeProj <- aeProject env
              let snap =
                    buildAutoSnapshot
                      provider
                      model
                      (apiModeName mode)
                      baseUrl
                      provers
                      activeProj
                      mergedCfg
                      (aoGoal opts)
                  (sysPrompt, userPrompt) = buildAutoPrompt snap
                  settings =
                    defaultSettings
                      { sMode = mode
                      , sBaseUrl = baseUrl
                      , sApiKey = apiKey
                      , sModel = model
                      , sProvider = provider
                      , sMaxTokens = Just 1024
                      , sSessionId = "fisher-config-auto"
                      , sTemperature = Just 0.0
                      , sResponseFormat = if mode == ChatCompletions then Just autoResponseFormat else Nothing
                      }
                  prepareFor history =
                    prepareMessages (PrepareInput baseUrl (Just sysPrompt) Nothing [] False) history
                  llmEnv = Env (sysUuidHex (aeSys env)) (\_ _ -> pure "[image omitted]")
                  userMsg = obj [("role", str "user"), ("content", str userPrompt)]
              trRes <- try @SomeException (aeTransport env)
              case trRes of
                Left e ->
                  failWith ("Failed to initialize HTTP transport: " <> T.pack (displayException e)) []
                Right tr -> do
                  let callOnce history = callModel (aeRuntime env) tr llmEnv settings (prepareFor history)
                  firstRes <- callOnce [userMsg]
                  case firstRes of
                    Left err -> failWith (errorClass err <> ": " <> errorText err) []
                    Right (CallInvalid _) -> failWith "Model returned an invalid response (no choices / content / output)." []
                    Right (CallOk outc1 _) -> do
                      let reply1 = extractAssistantText outc1
                      case parseAndValidateProposal mergedCfg reply1 of
                        Right prop | null (apRejected prop) -> applyDecision prop
                        firstFailure -> do
                          let repairMsg = buildRepairPrompt firstFailure
                              assistantText = if T.null (T.strip reply1) then "(empty response)" else reply1
                              retryHistory =
                                [ userMsg
                                , obj [("role", str "assistant"), ("content", str assistantText)]
                                , obj [("role", str "user"), ("content", str repairMsg)]
                                ]
                          retryRes <- callOnce retryHistory
                          case retryRes of
                            Left err -> failWith (errorClass err <> ": " <> errorText err) []
                            Right (CallInvalid _) -> failWith "Model returned an invalid response on retry (no choices / content / output)." []
                            Right (CallOk outc2 _) -> do
                              let reply2 = extractAssistantText outc2
                              case parseAndValidateProposal mergedCfg reply2 of
                                Left parseErr2 ->
                                  failWith ("Model proposal remained invalid after retry: " <> parseErr2) []
                                Right prop2
                                  | not (null (apRejected prop2)) ->
                                      failWith
                                        "Model proposal contained rejected configuration entries after retry; no changes were written."
                                        (apRejected prop2)
                                  | otherwise -> applyDecision prop2
  where
    renderJson :: Value -> Text
    renderJson = TE.decodeUtf8 . BL.toStrict . A.encode

    failWith :: Text -> [(Text, Text)] -> IO Int
    failWith msg rejected = do
      if aoJson opts
        then aeOut env (renderJson (errorToJson msg rejected))
        else do
          aeErr env msg
          mapM_ (\(k, why) -> aeErr env ("  " <> k <> ": " <> why)) rejected
      pure 1

    applyDecision :: AutoProposal -> IO Int
    applyDecision prop
      | null (apChanges prop) = do
          if aoJson opts
            then aeOut env (renderJson (proposalToJson False prop))
            else do
              aeOut env ("Summary: " <> apSummary prop)
              aeOut env "Current configuration already matches the recommendation; nothing to change."
          pure 0
      | aoDryRun opts || (aoJson opts && not (aoYes opts)) = do
          if aoJson opts
            then aeOut env (renderJson (proposalToJson False prop))
            else mapM_ (aeOut env) (renderProposalLines prop)
          pure 0
      | aoYes opts = do
          let patches = [(pcPath c, pcNew c) | c <- apChanges prop]
          applyConfigPatchesAt (aeHome env) patches >>= \case
            Left writeErr -> failWith writeErr []
            Right path -> do
              if aoJson opts
                then aeOut env (renderJson (proposalToJson True prop))
                else do
                  mapM_ (aeOut env) (renderProposalLines prop)
                  aeOut env ("✓ Applied " <> T.pack (show (length (apChanges prop))) <> " setting(s) to " <> T.pack path)
              pure 0
      | otherwise = do
          mapM_ (aeOut env) (renderProposalLines prop)
          interactive <- aeInteractive env
          if not interactive
            then do
              aeOut env "Non-interactive mode: no changes written. Re-run with --yes to apply or --dry-run to preview."
              pure 0
            else do
              let prompt = "Apply these changes to " <> T.pack (configPathIn (aeHome env)) <> "? [y/N] "
              confirmed <- aeConfirm env prompt
              if not confirmed
                then do
                  aeOut env "Cancelled; no changes written."
                  pure 0
                else do
                  let patches = [(pcPath c, pcNew c) | c <- apChanges prop]
                  applyConfigPatchesAt (aeHome env) patches >>= \case
                    Left writeErr -> failWith writeErr []
                    Right path -> do
                      aeOut env ("✓ Applied " <> T.pack (show (length (apChanges prop))) <> " setting(s) to " <> T.pack path)
                      pure 0

-- | Live CLI entry point for @fisher config auto@.
configAutoCli :: AutoOpts -> IO ()
configAutoCli opts = do
  fisherHome <- ensureFisherHome
  userHome <- getHomeDirectory
  sys <- newSysIO userHome fisherHome
  let env =
        AutoEnv
          { aeSys = sys
          , aeRuntime = systemRuntime
          , aeTransport = tlsTransport
          , aeHome = fisherHome
          , aeProvers = detectProvers
          , aeProject = detectActiveProject
          , aeInteractive = hIsTerminalDevice stdin
          , aeConfirm = askOn stdin
          , aeOut = \t -> TIO.putStrLn t >> hFlush stdout
          , aeErr = \t -> TIO.hPutStrLn stderr t >> hFlush stderr
          }
  code <- runConfigAuto env opts
  if code == 0 then pure () else exitWith (ExitFailure code)

autoResponseFormat :: PyVal
autoResponseFormat =
  obj
    [ ("type", str "json_schema")
    , ( "json_schema"
      , obj
          [ ("name", str "fisher_config_auto")
          , ("strict", PBool False)
          , ("schema", autoConfigResponseSchema)
          ]
      )
    ]

resolveModel :: Value -> Maybe Text -> Text
resolveModel mergedCfg overrideModel =
  let cfgModel = case getPath ["model"] mergedCfg of
        Just (String m) -> T.strip m
        Just (Object _) -> case getPath ["model", "default"] mergedCfg of
          Just (String m) -> T.strip m
          _ -> ""
        _ -> ""
      fallback = if T.null cfgModel then "anthropic/claude-opus-4.6" else cfgModel
   in fromMaybe fallback (nonEmptyText overrideModel)

extractAssistantText :: Outcome -> Text
extractAssistantText outc = case get "content" (oMessage outc) of
  Just (PStr s) -> s
  Just PNull -> ""
  Just v -> pyStrOf v
  Nothing -> ""

buildRepairPrompt :: Either Text AutoProposal -> Text
buildRepairPrompt = \case
  Left parseErr ->
    "Your previous response could not be parsed as a valid proposal: "
      <> parseErr
      <> "\nRespond ONLY with a valid JSON object matching "
      <> "{\"summary\": \"...\", \"changes\": [{\"key\": \"...\", \"value\": ..., \"reason\": \"...\"}]} "
      <> "using exclusively allow-listed keys."
  Right prop ->
    "Your previous response contained rejected configuration entries:\n"
      <> T.unlines ["- " <> k <> ": " <> why | (k, why) <- apRejected prop]
      <> "Remove all disallowed keys and fix any invalid values. Respond ONLY with a valid JSON object using exclusively the allow-listed keys and exact allowed types/bounds."

detectProvers :: IO [Text]
detectProvers = do
  hasLean <- (||) <$> hasExe "lean" <*> hasExe "lake"
  hasRocq <- (||) <$> hasExe "coqc" <*> hasExe "rocq"
  hasIsabelle <- hasExe "isabelle"
  pure $
    ["lean" | hasLean]
      <> ["rocq" | hasRocq]
      <> ["isabelle" | hasIsabelle]
  where
    hasExe name = isJust <$> findExecutable name

detectActiveProject :: IO (Maybe Text)
detectActiveProject = do
  r <- try @SomeException $ do
    (_, session) <- cliSession
    activeProjectSummary session
  pure (either (const Nothing) id r)

nonEmptyText :: Maybe Text -> Maybe Text
nonEmptyText Nothing = Nothing
nonEmptyText (Just t) =
  let s = T.strip t
   in if T.null s then Nothing else Just s
