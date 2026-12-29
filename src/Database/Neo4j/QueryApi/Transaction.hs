{-# LANGUAGE OverloadedStrings #-}
-- | Explicit transactions: several statements that are committed together or not at all.
--
-- 'Database.Neo4j.QueryApi.Client.query' runs one statement in a transaction of its own.
-- 'withTransaction' opens a transaction on the server, hands it to an action that runs
-- as many statements as it needs with 'queryTx', and then commits or rolls back.
--
-- > moved <- withTransaction conn $ \tx -> runExceptT $ do
-- >   _ <- ExceptT (queryTx tx "MATCH (a:Account {id: $from}) SET a.balance = a.balance - $n" debit)
-- >   _ <- ExceptT (queryTx tx "MATCH (a:Account {id: $to}) SET a.balance = a.balance + $n" credit)
-- >   pure ()
--
-- The server keeps an open transaction only for a while: one left idle longer than
-- @server.queryapi.transaction_idle_timeout@ is rolled back, and the next statement in it
-- fails. A statement that fails also closes its transaction on the server. Explicit
-- transactions need a single instance or Aura; a self-managed cluster does not offer them
-- through this API.
module Database.Neo4j.QueryApi.Transaction
  ( Tx
  , withTransaction
  , withTransactionIn
  , queryTx
  , rawRequestTx
  ) where

import Control.Exception (mask, onException)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import qualified Data.ByteString.Char8 as Char8
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text.Encoding
import Network.HTTP.Types (HeaderName, RequestHeaders, urlEncode)
import Database.Neo4j.QueryApi.Client (rowsOf)
import Database.Neo4j.QueryApi.Connection
import Database.Neo4j.QueryApi.Statement
import Database.Neo4j.QueryApi.Transport
import Database.Neo4j.QueryApi.Values

-- | One open transaction. It is only valid inside the action 'withTransaction' gives it
-- to: once that action returns, the transaction is committed or rolled back.
data Tx = Tx
  { txConn :: !Conn
  , txRoute :: !String
  -- ^ The route of the transaction, @\/tx\/{id}@.
  , txHeaders :: !RequestHeaders
  -- ^ What every request of the transaction must carry: the cluster member that holds it.
  }

-- | The header in which Aura names the cluster member that holds a transaction. Every
-- later request of that transaction must send the value back.
affinityHeader :: HeaderName
affinityHeader = "neo4j-cluster-affinity"

-- | The identifier of the transaction an answer belongs to (@transaction.id@).
transactionId :: Aeson.Value -> Maybe Text
transactionId = \case
  Aeson.Object body
    | Just (Aeson.Object transaction) <- KeyMap.lookup "transaction" body
    , Just (Aeson.String ident) <- KeyMap.lookup "id" transaction
    , not (Text.null ident) -> Just ident
  _ -> Nothing

-- | Open a transaction. Without an access mode no body is sent, and the server applies
-- its default (write).
open :: Conn -> Maybe AccessMode -> IO (Either Neo4jError Tx)
open conn mode = do
  sent <- send conn "POST" "/tx" [] (modeBody <$> mode)
  pure $ do
    answer <- sent
    value <- answerJson answer
    case transactionId value of
      Nothing -> Left (StatementFailed "the instance answered without a transaction to the request that opens one")
      Just ident ->
        Right Tx
          { txConn = conn
          , txRoute = "/tx/" <> Char8.unpack (urlEncode False (Text.Encoding.encodeUtf8 ident))
          , txHeaders = [header | header@(name, _) <- answerHeaders answer, name == affinityHeader]
          }
  where
    modeBody m = Aeson.encode (Aeson.object [("accessMode", Aeson.String (accessModeText m))])

-- | Commit a transaction.
commit :: Tx -> IO (Either Neo4jError ())
commit tx = do
  sent <- send (txConn tx) "POST" (txRoute tx <> "/commit") (txHeaders tx) Nothing
  pure (() <$ (sent >>= answerJson))

-- | Roll a transaction back. The answer has no body, so only its status is read.
rollback :: Tx -> IO (Either Neo4jError ())
rollback tx = do
  sent <- send (txConn tx) "DELETE" (txRoute tx) (txHeaders tx) Nothing
  pure (sent >>= answerOk)

-- | Run an action in a transaction, in the access mode the server defaults to (write).
--
-- The transaction is committed when the action returns a 'Right', and the result is
-- that value unless the commit itself fails. It is rolled back when the action returns a
-- 'Left', which is then the result, and when the action throws: the exception is thrown
-- again once the rollback was sent. Nothing the action wrote is kept after a rollback.
--
-- A 'Left' is also the result when the transaction cannot be opened; the action does
-- not run then.
withTransaction :: Conn -> (Tx -> IO (Either Neo4jError a)) -> IO (Either Neo4jError a)
withTransaction conn = runIn conn Nothing

-- | Like 'withTransaction', in the given access mode. With 'ReadAccess' the server
-- refuses any statement of the transaction that writes.
withTransactionIn :: AccessMode -> Conn -> (Tx -> IO (Either Neo4jError a)) -> IO (Either Neo4jError a)
withTransactionIn mode conn = runIn conn (Just mode)

-- | Open, run, then commit or roll back.
runIn :: Conn -> Maybe AccessMode -> (Tx -> IO (Either Neo4jError a)) -> IO (Either Neo4jError a)
runIn conn mode action = mask $ \restore -> do
  opened <- open conn mode
  case opened of
    Left e -> pure (Left e)
    Right tx -> do
      outcome <- restore (action tx) `onException` rollback tx
      case outcome of
        -- The server may have closed the transaction already (a failed statement does
        -- that), so what the rollback answers is not an error of its own.
        Left e -> Left e <$ rollback tx
        Right value -> do
          committed <- commit tx
          case committed of
            Left e -> Left e <$ rollback tx
            Right () -> pure (Right value)

-- | Send one statement in a transaction and return its raw answer, or an error.
rawRequestTx :: Tx -> Text -> [(Text, Param)] -> IO (Either Neo4jError Aeson.Value)
rawRequestTx tx statement params = case statementBody statement params of
  Left problem -> pure (Left (StatementFailed problem))
  Right body -> (>>= answerJson) <$> send (txConn tx) "POST" (txRoute tx) (txHeaders tx) (Just body)

-- | Run one parameterised statement in a transaction and return the rows of its answer.
-- What it writes is visible to the later statements of the same transaction, and to
-- everyone else only once the transaction is committed.
queryTx :: Tx -> Text -> [(Text, Param)] -> IO (Either Neo4jError [[Cell]])
queryTx tx statement params = do
  answer <- rawRequestTx tx statement params
  pure $ do
    value <- answer
    either (Left . StatementFailed) Right (rowsOf value)
