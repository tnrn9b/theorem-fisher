module Fisher.JsonSchemaSpec (spec) where

import qualified Data.Text as T
import Test.Hspec

import Fisher.JsonSchema (pformat, validateSchema)
import Fisher.Py.Value (PyVal (..), obj, str)

spec :: Spec
spec = describe "Fisher.JsonSchema" $ do
  it "accepts valid objects and rejects missing required properties or wrong types" $ do
    let schema =
          obj
            [ ("type", str "object")
            , ("properties", obj [("path", obj [("type", str "string"), ("minLength", PInt 1)]), ("limit", obj [("type", str "integer"), ("minimum", PInt 1)])])
            , ("required", PList [str "path"])
            , ("additionalProperties", PBool False)
            ]
    validateSchema schema (obj [("path", str "Foo.lean"), ("limit", PInt 10)]) `shouldBe` Nothing
    validateSchema schema (obj [("limit", PInt 10)]) `shouldSatisfy` maybe False ("'path' is a required property" `T.isInfixOf`)
    validateSchema schema (obj [("path", str "Foo.lean"), ("extra", PInt 1)]) `shouldSatisfy` maybe False ("Additional properties are not allowed" `T.isInfixOf`)
    validateSchema schema (obj [("path", str ""), ("limit", PInt 0)]) `shouldSatisfy` (/= Nothing)

  it "validates enum and formats wide nested structures via pformat" $ do
    let schema = obj [("type", str "object"), ("properties", obj [("next", obj [("type", str "string"), ("enum", PList [str "reply", str "read_file"])])]), ("required", PList [str "next"])]
    validateSchema schema (obj [("next", str "read_file")]) `shouldBe` Nothing
    validateSchema schema (obj [("next", str "unknown")]) `shouldSatisfy` maybe False ("is not one of" `T.isInfixOf`)
    pformat (obj [("a", PInt 1)]) `shouldBe` "{'a': 1}"
    let wide =
          obj
            [ ("alpha", str "a-very-long-string-value-for-testing-line-wrapping")
            , ("beta", PList [str "first-item", str "second-item", str "third-item"])
            ]
    pformat wide `shouldSatisfy` T.isInfixOf "\n "
