{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Test.Hspec
import Database.Neo4j.QueryApi
import qualified Database.Neo4j.QueryApi.AccessModeSpec as AccessModeSpec
import qualified Database.Neo4j.QueryApi.TransactionSpec as TransactionSpec
import qualified Database.Neo4j.QueryApi.ValuesSpec as ValuesSpec
import Data.Aeson
import Data.Aeson.Key qualified as K
import Data.Aeson.KeyMap qualified as KM
import Data.ByteString.Builder qualified as BB
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Vector as V

main :: IO ()
main = hspec $ do
  ValuesSpec.spec
  AccessModeSpec.spec
  TransactionSpec.spec
  describe "Neo4jQueryApi Parameters" $ do
    it "encodes simple params correctly" $ do
      let rendered p = either (error . T.unpack) id (renderParam p)
      map (BB.toLazyByteString . rendered)
          [ParamInt 42, ParamStr ("hello" :: Text), ParamFloat 3.14, ParamBool True]
        `shouldBe` ["42", "\"hello\"", "3.14", "true"]

    it "rejects NaN and infinite floats" $ do
      renderParam (ParamFloat (0/0)) `shouldSatisfy` isLeft
      renderParam (ParamFloat (1/0)) `shouldSatisfy` isLeft

  describe "Neo4jQueryApi StatementBody" $ do
    it "produces correct statement body JSON" $ do
      let params = [ ("x", ParamInt 1), ("y", ParamStr "test") ]
          stmt   = "MATCH (n) RETURN n"
          body   = either (error . T.unpack) id (statementBody stmt params)
          decoded = eitherDecode body :: Either String Value
      decoded `shouldSatisfy` isRight
      case decoded of
        Right (Object o) -> do
          KM.lookup "statement" o `shouldBe` Just (String stmt)
          let expectedParams = object
                [ K.fromText "x" .= (1 :: Int)
                , K.fromText "y" .= ("test" :: Text) ]
          KM.lookup "parameters" o `shouldBe` Just expectedParams
        _ -> expectationFailure "parse error"

  describe "Neo4jQueryApi Rows parsing" $ do
    it "parses typed rows correctly" $ do
      let val = object [ "data" .= object
                            [ "values" .= [ Array (V.fromList
                                    [ object ["$type" .= ("String" :: Text), "_value" .= ("a" :: Text)] ] )
                                , Array (V.fromList
                                    [ object ["$type" .= ("Integer" :: Text), "_value" .= ("1" :: Text)] ] )
                                ] ] ]
          result = rowsOf val
      result `shouldBe` Right [[CStr "a"], [CInt 1]]

isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _        = False

isRight :: Either a b -> Bool
isRight (Right _) = True
isRight _         = False
