-- | Tests for the parameters and values of the library.
module Database.Neo4j.QueryApi.ValuesSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Builder as Builder
import Data.ByteString.Lazy (ByteString)
import Data.Either (isLeft)
import Data.Scientific (scientific)
import Data.Text (Text)
import Test.Hspec
import Database.Neo4j.QueryApi

-- | Render a parameter as the bytes the body of a request holds.
rendered :: Param -> Either Text ByteString
rendered param = Builder.toLazyByteString <$> renderParam param

-- | A typed value of the Query API: @$type@ names the kind, @_value@ holds it.
typed :: Text -> Aeson.Value -> Aeson.Value
typed kind value = Aeson.object [("$type", Aeson.String kind), ("_value", value)]

spec :: Spec
spec = do
  describe "renderParam" $ do
    it "renders an integer, a float, a boolean and a text" $ do
      rendered (ParamInt 1) `shouldBe` Right "1"
      rendered (ParamFloat 2.5) `shouldBe` Right "2.5"
      rendered (ParamBool True) `shouldBe` Right "true"
      rendered (ParamStr "hi") `shouldBe` Right "\"hi\""
    it "keeps a list and a map apart" $ do
      rendered (ParamList [ParamInt 1, ParamInt 2]) `shouldBe` Right "[1,2]"
      rendered (ParamMap [("a", ParamBool True)]) `shouldBe` Right "{\"a\":true}"
    it "refuses a NaN and an infinity" $ do
      rendered (ParamFloat (0 / 0)) `shouldSatisfy` isLeft
      rendered (ParamFloat (1 / 0)) `shouldSatisfy` isLeft
  describe "decodeCell" $ do
    it "decodes the plain JSON shapes" $ do
      decodeCell (Aeson.String "x") `shouldBe` Right (CStr "x")
      decodeCell (Aeson.Number 1) `shouldBe` Right (CInt 1)
      decodeCell (Aeson.Number (scientific 5 (-1))) `shouldBe` Right (CFloat 0.5)
      decodeCell (Aeson.Bool True) `shouldBe` Right (CBool True)
      decodeCell Aeson.Null `shouldBe` Right CNull
      decodeCell (Aeson.toJSON [Aeson.String "a", Aeson.Number 2]) `shouldBe` Right (CList [CStr "a", CInt 2])
      decodeCell (Aeson.object [("a", Aeson.Number 3)]) `shouldBe` Right (CMap [("a", CInt 3)])
    it "decodes the typed shapes of the Query API" $ do
      decodeCell (typed "Integer" (Aeson.String "1")) `shouldBe` Right (CInt 1)
      decodeCell (typed "Float" (Aeson.String "1.0")) `shouldBe` Right (CFloat 1.0)
      decodeCell (typed "String" (Aeson.String "x")) `shouldBe` Right (CStr "x")
      decodeCell (typed "Boolean" (Aeson.Bool False)) `shouldBe` Right (CBool False)
      decodeCell (typed "List" (Aeson.toJSON [typed "Integer" (Aeson.String "2")])) `shouldBe` Right (CList [CInt 2])
      decodeCell (typed "Null" Aeson.Null) `shouldBe` Right CNull
    it "refuses a value of a type the library does not hold" $
      decodeCell (typed "Duration" (Aeson.String "PT1S")) `shouldSatisfy` isLeft
