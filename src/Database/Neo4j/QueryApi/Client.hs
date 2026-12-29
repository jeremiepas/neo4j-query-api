{-# LANGUAGE OverloadedStrings #-}
-- | The client for the HTTP Query API: sending statements, decoding the rows of an
-- answer, and reporting the errors of the API.
module Database.Neo4j.QueryApi.Client
  ( Neo4jError (..)
  , query
  , queryIn
  , rawRequest
  , rawRequestIn
  , rowsOf
  , errorText
  , describeHttp
  ) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString.Lazy (ByteString)
import Data.Foldable (toList)
import Data.Text (Text)
import Database.Neo4j.QueryApi.Connection
import Database.Neo4j.QueryApi.Values
import Database.Neo4j.QueryApi.Statement
import Database.Neo4j.QueryApi.Transport

-- | The rows of an answer, in the shape of the Query API.
rowsOf :: Aeson.Value -> Either Text [[Cell]]
rowsOf value = case value of
  Aeson.Object body
    | Just (Aeson.Object dataObj) <- KeyMap.lookup "data" body
    , Just (Aeson.Array rows) <- KeyMap.lookup "values" dataObj ->
        traverse
          (\row -> case row of
              Aeson.Array cells -> traverse decodeCell (toList cells)
              _ -> Left "a row that is not a list")
          (toList rows)
  _ -> Left "an answer without data"

-- | Send the body of one statement in an implicit transaction and return its raw answer.
sendStatement :: Conn -> Either Text ByteString -> IO (Either Neo4jError Aeson.Value)
sendStatement conn = \case
  Left problem -> pure (Left (StatementFailed problem))
  Right body -> (>>= answerJson) <$> send conn "POST" "" [] (Just body)

-- | The rows of a raw answer, or the reason it has none.
rowsOrError :: Either Neo4jError Aeson.Value -> Either Neo4jError [[Cell]]
rowsOrError answer = do
  value <- answer
  either (Left . StatementFailed) Right (rowsOf value)

-- | Send one statement and return its raw answer, or an error.
rawRequest :: Conn -> Text -> [(Text, Param)] -> IO (Either Neo4jError Aeson.Value)
rawRequest conn statement params = sendStatement conn (statementBody statement params)

-- | Send one statement in the given access mode and return its raw answer, or an error.
-- See 'queryIn'.
rawRequestIn :: AccessMode -> Conn -> Text -> [(Text, Param)] -> IO (Either Neo4jError Aeson.Value)
rawRequestIn mode conn statement params = sendStatement conn (statementBodyIn mode statement params)

-- | Run one parameterised statement and return the rows of its answer. The statement
-- runs alone in an implicit transaction, in the access mode the server defaults to
-- (write).
query :: Conn -> Text -> [(Text, Param)] -> IO (Either Neo4jError [[Cell]])
query conn statement params = rowsOrError <$> rawRequest conn statement params

-- | Run one parameterised statement in the given access mode and return the rows of its
-- answer.
--
-- With 'ReadAccess' the server itself refuses a statement that writes
-- (@Neo.ClientError.Statement.AccessMode@, reported as a 'StatementFailed'), and a
-- cluster may route the statement to a reader. A caller that must never change the graph
-- gets that guarantee from the server, not only from its own Cypher.
queryIn :: AccessMode -> Conn -> Text -> [(Text, Param)] -> IO (Either Neo4jError [[Cell]])
queryIn mode conn statement params = rowsOrError <$> rawRequestIn mode conn statement params
