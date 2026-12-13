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
      env <- newForensicsEnv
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
