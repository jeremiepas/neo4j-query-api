-- | A stand-in for a Neo4j instance, for the tests: a small HTTP server on the loopback
-- address that records each request it gets and answers the routes of the Query API the
-- way Neo4j 5 does. The library speaks to it over a real socket, so a test sees the
-- method, the path, the headers and the body the library really sends.
module FakeNeo4j
  ( Seen (..)
  , Reply (..)
  , withFakeNeo4j
  , route
  , jsonReply
  , errorReply
  , transactionRoute
  ) where

import Control.Concurrent (forkIO, killThread)
import Control.Exception (bracket, finally)
import Control.Monad (forever, void)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as Char8
import Data.Char (toLower)
import Data.IORef (atomicModifyIORef', newIORef, readIORef)
import Data.Maybe (fromMaybe)
import qualified Data.Text as Text
import Network.Socket
import Network.Socket.ByteString (recv, sendAll)
import Text.Read (readMaybe)
import Database.Neo4j.QueryApi (Conn, Neo4jSettings (..), newConn)

-- | One request the server got. The names of the headers are in lower case.
data Seen = Seen
  { seenMethod :: ByteString
  , seenPath :: ByteString
  , seenHeaders :: [(ByteString, ByteString)]
  , seenBody :: ByteString
  }
  deriving (Eq, Show)

-- | What the server answers.
data Reply = Reply
  { replyStatus :: Int
  , replyHeaders :: [(ByteString, ByteString)]
  , replyBody :: ByteString
  }

-- | The method and the path of a request, the two things most tests compare.
route :: Seen -> (ByteString, ByteString)
route seen = (seenMethod seen, seenPath seen)

-- | The route of the one transaction the server opens.
transactionRoute :: ByteString
transactionRoute = "/db/neo4j/query/v2/tx/t1"

-- | An answer with a JSON body.
jsonReply :: Int -> ByteString -> Reply
jsonReply status = Reply status [("Content-Type", "application/vnd.neo4j.query")]

-- | An answer that reports one error, in the shape of the Query API.
errorReply :: Int -> ByteString -> ByteString -> Reply
errorReply status code message =
  jsonReply status ("{\"errors\":[{\"code\":\"" <> code <> "\",\"message\":\"" <> message <> "\"}]}")

-- | What Neo4j 5 answers on each route: 202 with rows for a statement, an identifier
-- for a new transaction, bookmarks for a commit, and 200 without a body for a rollback.
neo4jReply :: Seen -> Reply
neo4jReply seen = case route seen of
  ("POST", "/db/neo4j/query/v2") -> jsonReply 202 ("{\"data\":" <> rows <> ",\"bookmarks\":[\"b0\"]}")
  ("POST", "/db/neo4j/query/v2/tx") -> jsonReply 202 ("{" <> transaction <> "}")
  ("POST", path)
    | path == transactionRoute -> jsonReply 202 ("{\"data\":" <> rows <> "," <> transaction <> "}")
    | path == transactionRoute <> "/commit" -> jsonReply 202 "{\"bookmarks\":[\"b1\"]}"
  ("DELETE", path)
    | path == transactionRoute -> Reply 200 [] ""
  _ -> errorReply 404 "Neo.ClientError.Request.Invalid" "no such route"
  where
    rows = "{\"fields\":[\"n\"],\"values\":[[{\"$type\":\"Integer\",\"_value\":\"1\"}]]}"
    transaction = "\"transaction\":{\"id\":\"t1\",\"expires\":\"2030-01-01T00:00:00Z\"}"

-- | Run an action against the server. The first argument answers the requests a test
-- cares about and leaves the others to 'neo4jReply'. The action gets a connection to the
-- server and a way to read the requests received so far, oldest first.
withFakeNeo4j :: (Seen -> Maybe Reply) -> (Conn -> IO [Seen] -> IO a) -> IO a
withFakeNeo4j override use = do
  received <- newIORef []
  let answer seen = do
        atomicModifyIORef' received (\seens -> (seen : seens, ()))
        pure (fromMaybe (neo4jReply seen) (override seen))
  bracket listening close $ \server -> do
    port <- socketPort server
    conn <- newConn Neo4jSettings
      { neo4jBaseUrl = Text.pack ("http://127.0.0.1:" <> show port)
      , neo4jDatabase = "neo4j"
      , neo4jUserName = "neo4j"
      , neo4jSecret = "secret"
      }
    bracket (forkIO (acceptLoop server answer)) killThread $ \_ ->
      use conn (reverse <$> readIORef received)
  where
    listening = do
      server <- socket AF_INET Stream defaultProtocol
      setSocketOption server ReuseAddr 1
      bind server (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
      listen server 16
      pure server
    acceptLoop server answer = forever $ do
      (client, _) <- accept server
      void (forkIO (serve client answer `finally` close client))

-- | Read one request, answer it, and let the caller close the connection.
serve :: Socket -> (Seen -> IO Reply) -> IO ()
serve client answer = do
  (headBytes, afterHead) <- readHead BS.empty
  case Char8.lines (Char8.filter (/= '\r') headBytes) of
    requestLine : headerLines
      | [verb, path, _version] <- Char8.words requestLine -> do
          let headers = map header headerLines
              size = fromMaybe 0 (lookup "content-length" headers >>= readMaybe . Char8.unpack)
          body <- readBody size afterHead
          reply <- answer (Seen verb path headers body)
          sendAll client (render reply)
    _ -> pure ()
  where
    readHead buffer = case BS.breakSubstring "\r\n\r\n" buffer of
      (before, rest)
        | not (BS.null rest) -> pure (before, BS.drop 4 rest)
        | otherwise -> do
            chunk <- recv client 4096
            if BS.null chunk then pure (buffer, BS.empty) else readHead (buffer <> chunk)
    readBody size buffer
      | BS.length buffer >= size = pure (BS.take size buffer)
      | otherwise = do
          chunk <- recv client 4096
          if BS.null chunk then pure buffer else readBody size (buffer <> chunk)
    header line =
      let (name, value) = Char8.break (== ':') line
      in (Char8.map toLower name, Char8.dropWhile (== ' ') (BS.drop 1 value))

-- | An answer as HTTP/1.1 bytes. The connection is closed after each answer, which
-- keeps the server to one request per connection.
render :: Reply -> ByteString
render reply =
  BS.intercalate "\r\n" $
    [ "HTTP/1.1 " <> Char8.pack (show (replyStatus reply)) <> " Answer"
    , "Content-Length: " <> Char8.pack (show (BS.length (replyBody reply)))
    , "Connection: close"
    ]
      <> [name <> ": " <> value | (name, value) <- replyHeaders reply]
      <> ["", replyBody reply]
