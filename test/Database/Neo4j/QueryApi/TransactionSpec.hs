-- | Tests for explicit transactions: which requests a transaction sends, in which order,
-- and what it returns when it commits, rolls back or cannot start.
module Database.Neo4j.QueryApi.TransactionSpec (spec) where

import Control.Exception (ErrorCall (..), throwIO)
import Data.ByteString (ByteString)
import Test.Hspec
import Database.Neo4j.QueryApi
import FakeNeo4j

open, statement, commit, rollback :: (ByteString, ByteString)
open = ("POST", "/db/neo4j/query/v2/tx")
statement = ("POST", transactionRoute)
commit = ("POST", transactionRoute <> "/commit")
rollback = ("DELETE", transactionRoute)

-- | Answer one route in a given way and leave the others to the server.
on :: (ByteString, ByteString) -> Reply -> Seen -> Maybe Reply
on wanted reply seen
  | route seen == wanted = Just reply
  | otherwise = Nothing

notFound :: Reply
notFound = errorReply 404 "Neo.ClientError.Request.Invalid" "Transaction was not found"

spec :: Spec
spec = describe "withTransaction" $ do
  it "opens, runs the statements, commits, and returns what the action returned" $
    withFakeNeo4j (const Nothing) $ \conn received -> do
      result <- withTransaction conn $ \tx -> do
        first <- queryTx tx "CREATE (n:A {k: $k}) RETURN 1 AS n" [("k", ParamInt 1)]
        second <- queryTx tx "CREATE (n:B) RETURN 1 AS n" []
        pure ((,) <$> first <*> second)
      result `shouldBe` Right ([[CInt 1]], [[CInt 1]])
      seen <- received
      map route seen `shouldBe` [open, statement, statement, commit]
      map seenBody (take 1 seen) `shouldBe` [""]

  it "rolls back and returns the Left when the action returns one" $
    withFakeNeo4j (const Nothing) $ \conn received -> do
      result <- withTransaction conn $ \tx -> do
        _ <- queryTx tx "CREATE (n:A) RETURN 1 AS n" []
        pure (Left (StatementFailed "the caller gave up") :: Either Neo4jError ())
      result `shouldBe` Left (StatementFailed "the caller gave up")
      seen <- received
      map route seen `shouldBe` [open, statement, rollback]

  it "rolls back and throws again when the action throws" $
    withFakeNeo4j (const Nothing) $ \conn received -> do
      let failing = withTransaction conn $ \tx -> do
            _ <- queryTx tx "CREATE (n:A) RETURN 1 AS n" []
            _ <- throwIO (ErrorCall "the action broke")
            pure (Right ())
      failing `shouldThrow` (== ErrorCall "the action broke")
      seen <- received
      map route seen `shouldBe` [open, statement, rollback]

  it "returns the error of a failed statement even though the server already closed the transaction" $ do
    let server seen
          | route seen == statement = Just (errorReply 400 "Neo.ClientError.Statement.SyntaxError" "Invalid input")
          | route seen == rollback = Just notFound
          | otherwise = Nothing
    withFakeNeo4j server $ \conn received -> do
      result <- withTransaction conn $ \tx -> queryTx tx "RETURN nope(" []
      result `shouldBe` Left (StatementFailed "the instance answered 400: Neo.ClientError.Statement.SyntaxError: Invalid input")
      seen <- received
      map route seen `shouldBe` [open, statement, rollback]

  it "returns the error of a commit the server refused" $
    withFakeNeo4j (on commit notFound) $ \conn received -> do
      result <- withTransaction conn $ \tx -> queryTx tx "RETURN 1 AS n" []
      result `shouldBe` Left (StatementFailed "the instance answered 404: Neo.ClientError.Request.Invalid: Transaction was not found")
      seen <- received
      map route seen `shouldBe` [open, statement, commit, rollback]

  it "does not run the action when the transaction cannot be opened" $ do
    let refused = errorReply 401 "Neo.ClientError.Security.Unauthorized" "Invalid credential."
    withFakeNeo4j (on open refused) $ \conn received -> do
      result <- withTransaction conn $ \_ -> do
        _ <- expectationFailure "the action ran without a transaction"
        pure (Right ())
      case result of
        Left (Unauthorized _) -> pure ()
        other -> expectationFailure ("expected Unauthorized, got " <> show other)
      seen <- received
      map route seen `shouldBe` [open]

  it "refuses an answer that opens no transaction" $
    withFakeNeo4j (on open (jsonReply 202 "{}")) $ \conn received -> do
      result <- withTransaction conn $ \_ -> pure (Right ())
      result `shouldBe` Left (StatementFailed "the instance answered without a transaction to the request that opens one")
      seen <- received
      map route seen `shouldBe` [open]

  it "sends the cluster member of the transaction back with every later request" $ do
    let opened = Reply 202 [("neo4j-cluster-affinity", "member-7")] "{\"transaction\":{\"id\":\"t1\"}}"
    withFakeNeo4j (on open opened) $ \conn received -> do
      result <- withTransaction conn $ \tx -> queryTx tx "RETURN 1 AS n" []
      result `shouldBe` Right [[CInt 1]]
      seen <- received
      map route seen `shouldBe` [open, statement, commit]
      map (lookup "neo4j-cluster-affinity" . seenHeaders) seen `shouldBe` [Nothing, Just "member-7", Just "member-7"]

  describe "withTransactionIn" $
    it "opens the transaction in the access mode asked for" $
      withFakeNeo4j (const Nothing) $ \conn received -> do
        result <- withTransactionIn ReadAccess conn $ \tx -> queryTx tx "RETURN 1 AS n" []
        result `shouldBe` Right [[CInt 1]]
        seen <- received
        map route seen `shouldBe` [open, statement, commit]
        map seenBody (take 1 seen) `shouldBe` ["{\"accessMode\":\"Read\"}"]
