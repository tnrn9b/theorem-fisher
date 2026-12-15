module Fisher.Cli.KnowledgeSpec (spec) where

import Data.Aeson (Value (..), eitherDecodeStrict, object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Vector as V
import Options.Applicative (ParserResult (..), defaultPrefs, execParserPure, info)
import System.Directory (createDirectoryIfMissing)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.Cli.Knowledge
import Fisher.Cli.ResearchMcp
import Fisher.Knowledge

spec :: Spec
spec = describe "Fisher.Cli.Knowledge & ResearchMcp" $ do
  it "parses fisher claims subcommands cleanly" $ do
    let parse args = execParserPure defaultPrefs (info claimsOptsParser mempty) args
    case parse ["--json", "list", "--kind", "formal_proof", "--min-priority", "high"] of
      Success opts -> do
        coJson opts `shouldBe` True
        coCmd opts `shouldBe` ClaimsList (Just KtFormalProof) (Just RpHigh)
      other -> expectationFailure ("unexpected list parse: " <> show other)
    case parse ["capture-file", "out.log", "-t", "Score", "-q", "acc=0.9", "-p", "high"] of
      Success opts ->
        coCmd opts `shouldBe` ClaimsCaptureFile "out.log" "Score" "acc=0.9" Nothing RpHigh
      other -> expectationFailure ("unexpected capture-file parse: " <> show other)
    case parse ["add-finding", "-t", "Conclusion", "-c", "It improved.", "-s", "C-1", "-s", "C-2"] of
      Success opts ->
        coCmd opts `shouldBe` ClaimsAddFinding "Conclusion" "It improved." [ClaimId "C-1", ClaimId "C-2"] RpMedium
      other -> expectationFailure ("unexpected add-finding parse: " <> show other)

  it "serves initialize, tools/list, verbatim evidence, formal_proof forensics, findings, and queries over JSON-RPC" $
    withSystemTempDirectory "fisher-research-mcp-test" $ \dir -> do
      let ws = dir </> "ws"
          db = dir </> "knowledge.sqlite"
      createDirectoryIfMissing True ws
      TIO.writeFile (ws </> "results.txt") "metric_a = 0.85\nmetric_b = 0.93\n"
      TIO.writeFile
        (ws </> "Demo.lean")
        ( T.unlines
            [ "def helper (n : Nat) : Nat := n + 1"
            , "theorem demo_ok (n : Nat) : helper n = n + 1 := rfl"
            ]
        )

      withKnowledgeStore db ws $ \ks -> do
        -- initialize
        Just (Object initResp) <-
          handleResearchMcpMessage
            ks
            ( object
                [ "jsonrpc" .= ("2.0" :: T.Text)
                , "id" .= (1 :: Int)
                , "method" .= ("initialize" :: T.Text)
                , "params" .= object ["protocolVersion" .= ("2025-11-25" :: T.Text)]
                ]
            )
        KM.member "result" initResp `shouldBe` True

        -- tools/list
        Just (Object listResp) <-
          handleResearchMcpMessage
            ks
            (object ["jsonrpc" .= ("2.0" :: T.Text), "id" .= (2 :: Int), "method" .= ("tools/list" :: T.Text)])
        case KM.lookup "result" listResp of
          Just (Object r) | Just (Array ts) <- KM.lookup "tools" r ->
            V.length ts `shouldBe` 7
          other -> expectationFailure ("unexpected tools/list: " <> show other)

        -- capture_formal_proof on Demo.lean :: demo_ok
        fpPayload <-
          callToolOk ks 3 "capture_formal_proof" $
            object
              [ "path" .= (ws </> "Demo.lean")
              , "declaration" .= ("demo_ok" :: T.Text)
              ]
        fpId <- extractClaimId fpPayload
        T.isPrefixOf "C-" fpId `shouldBe` True

        -- capture_file_evidence
        evPayload <-
          callToolOk ks 4 "capture_file_evidence" $
            object
              [ "title" .= ("Metric B result" :: T.Text)
              , "sources" .= [object ["file_path" .= ("results.txt" :: T.Text), "content" .= ("metric_b = 0.93" :: T.Text)]]
              ]
        evId <- extractClaimId evPayload

        -- add_finding citing the formal_proof + file evidence
        fPayload <-
          callToolOk ks 5 "add_finding" $
            object
              [ "title" .= ("Verified demo_ok and metric B" :: T.Text)
              , "content" .= ("demo_ok compiles cleanly with 0 sorries and metric B reaches 0.93." :: T.Text)
              , "sources" .= ([fpId, evId] :: [T.Text])
              , "recall_priority" .= ("high" :: T.Text)
              ]
        fId <- extractClaimId fPayload

        -- get_claims search finds the finding
        qPayload <-
          callToolOk ks 6 "get_claims" $
            object ["query" .= ("demo_ok metric" :: T.Text)]
        case qPayload of
          Object o | Just (Array cs) <- KM.lookup "claims" o ->
            V.length cs `shouldSatisfy` (>= 1)
          other -> expectationFailure ("unexpected get_claims payload: " <> show other)

        -- delete_finding works
        delPayload <-
          callToolOk ks 7 "delete_finding" $
            object ["claim_id" .= fId]
        case delPayload of
          Object o -> KM.lookup "deleted" o `shouldBe` Just (Bool True)
          other -> expectationFailure ("unexpected delete_finding payload: " <> show other)

callToolOk :: KnowledgeStore -> Int -> T.Text -> Value -> IO Value
callToolOk ks rid name args = do
  mResp <-
    handleResearchMcpMessage
      ks
      ( object
          [ "jsonrpc" .= ("2.0" :: T.Text)
          , "id" .= rid
          , "method" .= ("tools/call" :: T.Text)
          , "params" .= object ["name" .= name, "arguments" .= args]
          ]
      )
  case mResp of
    Just (Object resp)
      | Just (Object res) <- KM.lookup "result" resp
      , KM.lookup "isError" res == Just (Bool False)
      , Just (Array content) <- KM.lookup "content" res
      , (Object c0 : _) <- V.toList content
      , Just (String txt) <- KM.lookup "text" c0 ->
          either fail pure (eitherDecodeStrict (TE.encodeUtf8 txt))
    other -> fail ("tool " <> T.unpack name <> " failed: " <> show other)

extractClaimId :: Value -> IO T.Text
extractClaimId (Object o) = case KM.lookup "claim_id" o of
  Just (String cid) -> pure cid
  other -> fail ("missing claim_id: " <> show other)
extractClaimId other = fail ("expected claim JSON object, got: " <> show other)
