{-# LANGUAGE OverloadedStrings #-}
-- | The client for the HTTP Query API: sending statements, decoding the rows of an
-- answer, and reporting the errors of the API.
module Database.Neo4j.QueryApi.Client
  ( Neo4jError (..)
  , query
  , rawRequest
  , rowsOf
  , errorText
  , describeHttp
  ) where

import Control.Exception (try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import Data.Text (Text, intercalate, pack, unpack)
import qualified Data.Text.Encoding as Text.Encoding
import Network.HTTP.Client
  ( HttpException(..)
  , Request(..)
  , RequestBody(..)
  , applyBasicAuth
  , httpLbs
  , parseRequest
  , responseBody
  , responseStatus
  )
import Network.HTTP.Types (hAccept, hContentType, statusCode)
import Database.Neo4j.QueryApi.Connection
import Database.Neo4j.QueryApi.Values
import Database.Neo4j.QueryApi.Statement

-- | The errors of the API, as a type.
--
-- * 'CannotReach' — nothing came back at all.
-- * 'Unauthorized' — the instance refused the credentials.
-- * 'StatementFailed' — the statement failed, or the answer was not an answer.
data Neo4jError
  = CannotReach Text
  -- ^ Nothing came back; the message says why.
  | Unauthorized Text
  -- ^ The instance refused the credentials.
  | StatementFailed Text
  -- ^ The statement failed, or the answer could not be read, and the message says
  -- what the instance answered.
  deriving (Eq, Show)

-- | A user friendly description of an HTTP exception, without the request: the request
-- holds the credentials.
describeHttp :: Text -> HttpException -> Text
describeHttp base = \case
  HttpExceptionRequest _ content -> "cannot reach " <> base <> ": " <> pack (show content)
  InvalidUrlException _ why -> "'" <> base <> "' is not an address: " <> pack why

-- | A quick check for an error array in the body of an answer.
hasErrors :: Aeson.Value -> Bool
hasErrors = \case
  Aeson.Object o
    | Just (Aeson.Array errs) <- KeyMap.lookup "errors" o -> not (null (toList errs))
  _ -> False

-- | The error message of an answer that carries an errors array.
errorText :: Aeson.Value -> Text
errorText body = case body of
  Aeson.Object o
    | Just (Aeson.Array errs) <- KeyMap.lookup "errors" o ->
        intercalate "; "
          [ code <> ": " <> message
          | Aeson.Object entry <- toList errs
          , let code = textOf "code" entry
          , let message = textOf "message" entry
          ]
  _ -> "no explanation given"
  where
    textOf name entry = case KeyMap.lookup (Key.fromText name) entry of
      Just (Aeson.String t) -> t
      _ -> ""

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

-- | Send one statement and return its raw answer, or an error.
rawRequest :: Conn -> Text -> [(Text, Param)] -> IO (Either Neo4jError Aeson.Value)
rawRequest conn statement params = do
  case statementBody statement params of
    Left problem -> pure (Left (StatementFailed problem))
    Right body -> do
      let settings = connSettings conn
          dbPath = "/db/" <> unpack (neo4jDatabase settings) <> "/query/v2"
          authUser = Text.Encoding.encodeUtf8 (neo4jUserName settings)
          authSecret = Text.Encoding.encodeUtf8 (neo4jSecret settings)
      built <- try (parseRequest (connBase conn <> dbPath))
      case built of
        Left e -> pure (Left (CannotReach (describeHttp (neo4jBaseUrl settings) e)))
        Right request -> do
          let request' =
                applyBasicAuth authUser authSecret
                  request
                    { method = "POST"
                    , requestHeaders =
                        [ (hAccept, "application/vnd.neo4j.query")
                        , (hContentType, "application/json")
                        ]
                    , requestBody = RequestBodyLBS body
                    -- The body of an error says what is wrong, so read it rather than
                    -- throw on the status.
                    , checkResponse = \_ _ -> pure ()
                    }
          sent <- try (httpLbs request' (connManager conn))
          case sent of
            Left e -> pure (Left (CannotReach (describeHttp (neo4jBaseUrl settings) e)))
            Right response ->
              let status = statusCode (responseStatus response)
              in if status == 401
                   then pure (Left (Unauthorized ("the instance at " <> neo4jBaseUrl settings <> " refused the credentials")))
                   else case Aeson.eitherDecode (responseBody response) of
                     Left _ -> pure (Left (StatementFailed ("the instance answered " <> pack (show status) <> " with something that is not JSON")))
                     Right value
                       | status >= 400 || hasErrors value ->
                           pure (Left (StatementFailed ("the instance answered " <> pack (show status) <> ": " <> errorText value)))
                       | otherwise -> pure (Right value)

-- | Run one parameterised statement and return the rows of its answer.
query :: Conn -> Text -> [(Text, Param)] -> IO (Either Neo4jError [[Cell]])
query conn statement params = do
  answer <- rawRequest conn statement params
  pure $ case answer of
    Left e -> Left e
    Right value -> case rowsOf value of
      Left problem -> Left (StatementFailed problem)
      Right rows -> Right rows
