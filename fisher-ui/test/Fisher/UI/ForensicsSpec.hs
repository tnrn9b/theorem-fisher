module Fisher.UI.ForensicsSpec (spec) where

import qualified Data.Aeson as A
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.IO as TIO
import qualified Data.Vector as V
import Network.HTTP.Types (methodGet, methodPost, statusCode, urlEncode)
import Network.Wai (Request (..))
import Network.Wai.Test (SRequest (..), defaultRequest, request, runSession, setPath, srequest, simpleBody, simpleStatus)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

import Fisher.UI.Access (Gate (..))
import Fisher.UI.Api.Forensics (forensicsApi, newForensicsEnv)
import Fisher.UI.Fixture (gate)
import Fisher.UI.Server (serve)

key :: T.Text -> A.Value -> A.Value
key k = \case
  A.Object o -> maybe A.Null id (KM.lookup (K.fromText k) o)
  _ -> A.Null

arr :: A.Value -> [A.Value]
arr = \case
  A.Array xs -> V.toList xs
  _ -> []

sampleLean :: T.Text
sampleLean =
  T.unlines
    [ "namespace ApiDemo"
    , "def realClass : Prop := True"
    , "def sneakyAlias : Prop := realClass"
    , "theorem mainClaim : sneakyAlias := by"
    , "  sorry"
    , "end ApiDemo"
    ]

spec :: Spec
spec = describe "/api/forensics/*" $ do
  it "loads a Lean file, slices subgraphs, finds paths, searches, inspects nodes, and exports Mermaid/DOT" $ do
    withSystemTempDirectory "fisher-ui-forensics" $ \dir -> do
      let f = dir </> "Demo.lean"
      TIO.writeFile f sampleLean
      env <- newForensicsEnv dir
      let app = serve gate [forensicsApi env]
          authHeaders =
            [ ("Host", "127.0.0.1:8732")
            , ("Cookie", "fisher_ui_8732=" <> TE.encodeUtf8 (gToken gate))
            , ("Origin", "http://127.0.0.1:8732")
            ]
          qPath = urlEncode True (TE.encodeUtf8 (T.pack f))
          doGet rawPath =
            runSession
              (request (setPath defaultRequest {requestMethod = methodGet, requestHeaderHost = Just "127.0.0.1:8732", requestHeaders = authHeaders} rawPath))
              app
          doPost rawPath body =
            runSession
              ( srequest
                  ( SRequest
                      (setPath defaultRequest {requestMethod = methodPost, requestHeaderHost = Just "127.0.0.1:8732", requestHeaders = ("Content-Type", "application/json") : authHeaders} rawPath)
                      body
                  )
              )
              app
          decodeJson bs = case A.eitherDecode bs of
            Right v -> pure v
            Left e -> expectationFailure ("invalid JSON: " <> e) >> pure A.Null

      -- 1. POST /api/forensics/load
      rLoad <- doPost "/api/forensics/load" (A.encode (A.object ["path" A..= f]))
      statusCode (simpleStatus rLoad) `shouldBe` 200
      vLoad <- decodeJson (simpleBody rLoad)
      key "nodeCount" (key "summary" vLoad) `shouldBe` A.Number 3

      -- 2. GET /api/forensics/subgraph
      rSub <- doGet ("/api/forensics/subgraph?path=" <> qPath <> "&focus=mainClaim&dir=backward&depth=2")
      statusCode (simpleStatus rSub) `shouldBe` 200
      vSub <- decodeJson (simpleBody rSub)
      length (arr (key "nodes" vSub)) `shouldBe` 3
      length (arr (key "edges" vSub)) `shouldBe` 2

      -- 3. GET /api/forensics/path
      rPath <- doGet ("/api/forensics/path?path=" <> qPath <> "&from=mainClaim&to=realClass")
      statusCode (simpleStatus rPath) `shouldBe` 200
      vPath <- decodeJson (simpleBody rPath)
      key "found" vPath `shouldBe` A.Bool True
      length (arr (key "steps" vPath)) `shouldBe` 2

      -- 4. GET /api/forensics/node
      rNode <- doGet ("/api/forensics/node?path=" <> qPath <> "&id=ApiDemo.sneakyAlias")
      statusCode (simpleStatus rNode) `shouldBe` 200
      vNode <- decodeJson (simpleBody rNode)
      arr (key "flags" (key "node" vNode)) `shouldContain` [A.String "alias_def"]

      -- 5. GET /api/forensics/search
      rSearch <- doGet ("/api/forensics/search?path=" <> qPath <> "&flag=sorry")
      statusCode (simpleStatus rSearch) `shouldBe` 200
      vSearch <- decodeJson (simpleBody rSearch)
      key "count" vSearch `shouldBe` A.Number 1

      -- 6. GET /api/forensics/export
      rExp <- doGet ("/api/forensics/export?path=" <> qPath <> "&focus=mainClaim&format=mermaid")
      statusCode (simpleStatus rExp) `shouldBe` 200
      vExp <- decodeJson (simpleBody rExp)
      key "content" vExp `shouldSatisfy` \case
        A.String t -> "flowchart TD" `T.isInfixOf` t
        _ -> False

      -- 7. Missing file returns 422
      rBad <- doPost "/api/forensics/load" (A.encode (A.object ["path" A..= ("/no/such/file.lean" :: String)]))
      statusCode (simpleStatus rBad) `shouldBe` 422
      BS.length (BL.toStrict (simpleBody rBad)) `shouldSatisfy` (> 0)
      BC.null (BL.toStrict (simpleBody rBad)) `shouldBe` False

  it "uploads single and multi-file Lean payloads in memory, queries them, and rejects bad filenames" $ do
    withSystemTempDirectory "fisher-ui-forensics-up" $ \dir -> do
      env <- newForensicsEnv dir
      let app = serve gate [forensicsApi env]
          authHeaders =
            [ ("Host", "127.0.0.1:8732")
            , ("Cookie", "fisher_ui_8732=" <> TE.encodeUtf8 (gToken gate))
            , ("Origin", "http://127.0.0.1:8732")
            ]
          doGet rawPath =
            runSession
              (request (setPath defaultRequest {requestMethod = methodGet, requestHeaderHost = Just "127.0.0.1:8732", requestHeaders = authHeaders} rawPath))
              app
          doPost rawPath body =
            runSession
              ( srequest
                  ( SRequest
                      (setPath defaultRequest {requestMethod = methodPost, requestHeaderHost = Just "127.0.0.1:8732", requestHeaders = ("Content-Type", "application/json") : authHeaders} rawPath)
                      body
                  )
              )
              app
          decodeJson bs = case A.eitherDecode bs of
            Right v -> pure v
            Left e -> expectationFailure ("invalid JSON: " <> e) >> pure A.Null

      -- 1. Multi-file upload resolves cross-file dependencies in memory
      let payload =
            A.object
              [ "files"
                  A..= [ A.object ["path" A..= ("Base.lean" :: T.Text), "content" A..= ("namespace Up\ndef basePred : Prop := True\nend Up\n" :: T.Text)]
                       , A.object ["path" A..= ("Main.lean" :: T.Text), "content" A..= ("import Base\nnamespace Up\ndef aliasPred : Prop := basePred\ntheorem topThm : aliasPred := by\n  sorry\nend Up\n" :: T.Text)]
                       ]
              ]
      rUp <- doPost "/api/forensics/upload" (A.encode payload)
      statusCode (simpleStatus rUp) `shouldBe` 200
      vUp <- decodeJson (simpleBody rUp)
      key "nodeCount" (key "summary" vUp) `shouldBe` A.Number 3
      key "fileCount" (key "summary" vUp) `shouldBe` A.Number 2
      uploadKey <- case key "root" (key "summary" vUp) of
        A.String t | "upload:" `T.isPrefixOf` t -> pure t
        other -> expectationFailure ("expected upload: root, got " <> show other) >> pure ""

      -- 2. Subsequent GET /subgraph and /path work seamlessly with upload:... handle
      let qUp = urlEncode True (TE.encodeUtf8 uploadKey)
      rPath <- doGet ("/api/forensics/path?path=" <> qUp <> "&from=topThm&to=basePred")
      statusCode (simpleStatus rPath) `shouldBe` 200
      vPath <- decodeJson (simpleBody rPath)
      key "found" vPath `shouldBe` A.Bool True
      length (arr (key "steps" vPath)) `shouldBe` 2

      -- 3. Rejects non-.lean files and path traversal
      rNonLean <- doPost "/api/forensics/upload" (A.encode (A.object ["name" A..= ("notes.txt" :: T.Text), "content" A..= ("hello" :: T.Text)]))
      statusCode (simpleStatus rNonLean) `shouldBe` 400

      rTrav <- doPost "/api/forensics/upload" (A.encode (A.object ["name" A..= ("../escape.lean" :: T.Text), "content" A..= ("def x := 1" :: T.Text)]))
      statusCode (simpleStatus rTrav) `shouldBe` 400

      -- 4. Unknown upload handle returns 422 cleanly without touching disk
      rExpired <- doGet "/api/forensics/overview?path=upload:999/gone.lean"
      statusCode (simpleStatus rExpired) `shouldBe` 422

  it "uploads source documents (.tex/.pdf/.md) for autoformalization, lists them, and rejects unsafe names" $ do
    withSystemTempDirectory "fisher-ui-forensics-docs" $ \dir -> do
      env <- newForensicsEnv dir
      let app = serve gate [forensicsApi env]
          authHeaders =
            [ ("Host", "127.0.0.1:8732")
            , ("Cookie", "fisher_ui_8732=" <> TE.encodeUtf8 (gToken gate))
            , ("Origin", "http://127.0.0.1:8732")
            ]
          doGet rawPath =
            runSession
              (request (setPath defaultRequest {requestMethod = methodGet, requestHeaderHost = Just "127.0.0.1:8732", requestHeaders = authHeaders} rawPath))
              app
          doPostBin rawPath body =
            runSession
              ( srequest
                  ( SRequest
                      (setPath defaultRequest {requestMethod = methodPost, requestHeaderHost = Just "127.0.0.1:8732", requestHeaders = ("Content-Type", "application/octet-stream") : authHeaders} rawPath)
                      body
                  )
              )
              app
          decodeJson bs = case A.eitherDecode bs of
            Right v -> pure v
            Left e -> expectationFailure ("invalid JSON: " <> e) >> pure A.Null

      -- 1. Upload LaTeX document -> saved on disk with text preview + /autoformalize command
      rTex <- doPostBin "/api/forensics/upload-doc?name=theorem_notes.tex" "\\begin{theorem} 1 + 1 = 2 \\end{theorem}\n"
      statusCode (simpleStatus rTex) `shouldBe` 200
      vTex <- decodeJson (simpleBody rTex)
      key "name" vTex `shouldBe` A.String "theorem_notes.tex"
      key "ext" vTex `shouldBe` A.String ".tex"
      key "preview" vTex `shouldSatisfy` \case
        A.String t -> "\\begin{theorem}" `T.isInfixOf` t
        _ -> False
      key "suggestedCommand" vTex `shouldSatisfy` \case
        A.String t -> "/autoformalize " `T.isPrefixOf` t && "theorem_notes.tex" `T.isSuffixOf` t
        _ -> False

      -- 2. Upload binary PDF -> saved on disk with null preview
      rPdf <- doPostBin "/api/forensics/upload-doc?name=paper.pdf" "%PDF-1.4\n%binary\n"
      statusCode (simpleStatus rPdf) `shouldBe` 200
      vPdf <- decodeJson (simpleBody rPdf)
      key "ext" vPdf `shouldBe` A.String ".pdf"
      key "preview" vPdf `shouldBe` A.Null

      -- 3. GET /api/forensics/uploads lists both saved docs
      rList <- doGet "/api/forensics/uploads"
      statusCode (simpleStatus rList) `shouldBe` 200
      vList <- decodeJson (simpleBody rList)
      length (arr (key "uploads" vList)) `shouldBe` 2

      -- 4. Rejects disallowed extensions, path traversal, and empty uploads
      rBadExt <- doPostBin "/api/forensics/upload-doc?name=evil.sh" "echo hi"
      statusCode (simpleStatus rBadExt) `shouldBe` 400

      rBadPath <- doPostBin "/api/forensics/upload-doc?name=../escape.tex" "hi"
      statusCode (simpleStatus rBadPath) `shouldBe` 400

      rEmpty <- doPostBin "/api/forensics/upload-doc?name=empty.md" ""
      statusCode (simpleStatus rEmpty) `shouldBe` 400
