-- | Tests for the access mode of a statement in an implicit transaction.
module Database.Neo4j.QueryApi.AccessModeSpec (spec) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as Lazy
import Test.Hspec
import Database.Neo4j.QueryApi
import FakeNeo4j

-- | The value of one key of a JSON body, when the body is an object that has it.
keyOf :: Aeson.Key -> ByteString -> Maybe Aeson.Value
keyOf name body = case Aeson.decodeStrict body of
  Just (Aeson.Object keys) -> KeyMap.lookup name keys
  _ -> Nothing

spec :: Spec
spec = do
  describe "statementBodyIn" $ do
    it "names the access mode next to the statement and its parameters" $ do
      let body mode = Lazy.toStrict <$> statementBodyIn mode "RETURN $n" [("n", ParamInt 1)]
      fmap (keyOf "accessMode") (body ReadAccess) `shouldBe` Right (Just (Aeson.String "Read"))
      fmap (keyOf "accessMode") (body WriteAccess) `shouldBe` Right (Just (Aeson.String "Write"))
      fmap (keyOf "statement") (body ReadAccess) `shouldBe` Right (Just (Aeson.String "RETURN $n"))
      fmap (keyOf "parameters") (body ReadAccess) `shouldBe` Right (Just (Aeson.object [("n", Aeson.Number 1)]))
    it "refuses a parameter the API cannot carry" $
      statementBodyIn ReadAccess "RETURN $n" [("n", ParamFloat (0 / 0))] `shouldSatisfy` either (const True) (const False)

  describe "statementBody" $
    it "names no access mode, so the server applies its default" $
      fmap (keyOf "accessMode" . Lazy.toStrict) (statementBody "RETURN 1" []) `shouldBe` Right Nothing

  describe "queryIn" $ do
    it "sends the read access mode with the statement and returns the rows" $
      withFakeNeo4j (const Nothing) $ \conn received -> do
        rows <- queryIn ReadAccess conn "RETURN 1 AS n" []
        rows `shouldBe` Right [[CInt 1]]
        seen <- received
        map route seen `shouldBe` [("POST", "/db/neo4j/query/v2")]
        map (keyOf "accessMode" . seenBody) seen `shouldBe` [Just (Aeson.String "Read")]
    it "sends the write access mode when asked for it" $
      withFakeNeo4j (const Nothing) $ \conn received -> do
        _ <- queryIn WriteAccess conn "RETURN 1 AS n" []
        seen <- received
        map (keyOf "accessMode" . seenBody) seen `shouldBe` [Just (Aeson.String "Write")]
    it "reports a write the server refused in read mode" $ do
      let refuse _ = Just (errorReply 400 "Neo.ClientError.Statement.AccessMode" "Writing in read access mode not allowed")
      withFakeNeo4j refuse $ \conn _ -> do
        rows <- queryIn ReadAccess conn "CREATE (n) RETURN 1" []
        rows `shouldBe` Left (StatementFailed "the instance answered 400: Neo.ClientError.Statement.AccessMode: Writing in read access mode not allowed")

  describe "query" $
    it "still sends no access mode" $
      withFakeNeo4j (const Nothing) $ \conn received -> do
        rows <- query conn "RETURN 1 AS n" []
        rows `shouldBe` Right [[CInt 1]]
        seen <- received
        map (keyOf "accessMode" . seenBody) seen `shouldBe` [Nothing]
        map (lookup "authorization" . seenHeaders) seen `shouldBe` [Just "Basic bmVvNGo6c2VjcmV0"]
