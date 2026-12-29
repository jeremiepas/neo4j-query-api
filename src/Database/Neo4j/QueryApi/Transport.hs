{-# LANGUAGE OverloadedStrings #-}
-- | The one place that speaks HTTP: it sends a request to a route of the Query API and
-- turns what comes back into an answer or an error of the API. The module is not part of
-- the public interface; the client and the transactions are built on it.
module Database.Neo4j.QueryApi.Transport
  ( Neo4jError (..)
  , Answer (..)
  , send
  , answerJson
  , answerOk
  , errorText
  , describeHttp
  ) where

import Control.Exception (try)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString.Lazy (ByteString)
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
  , responseHeaders
  , responseStatus
  )
import Network.HTTP.Types (Method, RequestHeaders, ResponseHeaders, hAccept, hContentType, statusCode)
import Database.Neo4j.QueryApi.Connection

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

-- | What the instance sent back for one request, before it is read as JSON.
data Answer = Answer
  { answerStatus :: !Int
  , answerHeaders :: !ResponseHeaders
  , answerBody :: !ByteString
  }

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

-- | Send one request to a route under @\/db\/{database}\/query\/v2@ and return what came
-- back. The route is what follows that prefix: empty for a statement in an implicit
-- transaction, @\/tx@ and below for the explicit ones. Nothing is thrown for a status: the
-- body of an error says what is wrong, so the caller reads it.
send :: Conn -> Method -> String -> RequestHeaders -> Maybe ByteString -> IO (Either Neo4jError Answer)
send conn verb route extraHeaders body = do
  let settings = connSettings conn
      dbPath = "/db/" <> unpack (neo4jDatabase settings) <> "/query/v2"
      authUser = Text.Encoding.encodeUtf8 (neo4jUserName settings)
      authSecret = Text.Encoding.encodeUtf8 (neo4jSecret settings)
      unreachable = Left . CannotReach . describeHttp (neo4jBaseUrl settings)
  built <- try (parseRequest (connBase conn <> dbPath <> route))
  case built of
    Left e -> pure (unreachable e)
    Right request -> do
      let request' =
            applyBasicAuth authUser authSecret
              request
                { method = verb
                , requestHeaders =
                    [ (hAccept, "application/vnd.neo4j.query")
                    , (hContentType, "application/json")
                    ] <> extraHeaders
                , requestBody = maybe (requestBody request) RequestBodyLBS body
                , checkResponse = \_ _ -> pure ()
                }
      sent <- try (httpLbs request' (connManager conn))
      pure $ case sent of
        Left e -> unreachable e
        Right response
          | statusCode (responseStatus response) == 401 ->
              Left (Unauthorized ("the instance at " <> neo4jBaseUrl settings <> " refused the credentials"))
          | otherwise ->
              Right Answer
                { answerStatus = statusCode (responseStatus response)
                , answerHeaders = responseHeaders response
                , answerBody = responseBody response
                }

-- | The JSON of an answer, or the error it reports: a status of 400 and above, or an
-- errors array in the body.
answerJson :: Answer -> Either Neo4jError Aeson.Value
answerJson answer = case Aeson.eitherDecode (answerBody answer) of
  Left _ -> Left (StatementFailed ("the instance answered " <> status <> " with something that is not JSON"))
  Right value
    | answerStatus answer >= 400 || hasErrors value ->
        Left (StatementFailed ("the instance answered " <> status <> ": " <> errorText value))
    | otherwise -> Right value
  where
    status = pack (show (answerStatus answer))

-- | Whether an answer reports success, for a route that answers without a body (a
-- rollback): only the status is read, and the body when it explains a refusal.
answerOk :: Answer -> Either Neo4jError ()
answerOk answer
  | answerStatus answer < 400 = Right ()
  | otherwise = Left (StatementFailed ("the instance answered " <> status <> ": " <> why))
  where
    status = pack (show (answerStatus answer))
    why = either (const "no explanation given") errorText (Aeson.eitherDecode (answerBody answer))
