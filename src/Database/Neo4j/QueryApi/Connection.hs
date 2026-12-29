{-# LANGUAGE OverloadedStrings #-}
-- | Contains the types and functions for establishing a connection to a Neo4j 5 instance
-- over the HTTP Query API (v2).
--
-- The connection carries the address, the database, basic authentication
-- and one shared HTTP client 'Manager' that every request reuses.
module Database.Neo4j.QueryApi.Connection
  ( Neo4jSettings (..)
  , Conn (..)
  , newConn
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import Network.HTTP.Client
  ( Manager
  , defaultManagerSettings
  , managerResponseTimeout
  , newManager
  , responseTimeoutMicro
  )

-- | Settings for a connection. The secret is never shown.
data Neo4jSettings = Neo4jSettings
  { neo4jBaseUrl :: Text   -- ^ The address, for example @http://localhost:7477@.
  , neo4jDatabase :: Text  -- ^ The database, for example @neo4j@.
  , neo4jUserName :: Text  -- ^ The user name used for Basic auth.
  , neo4jSecret :: Text    -- ^ The password, never shown.
  }

instance Show Neo4jSettings where
  show s = "Neo4jSettings "
        <> show (neo4jBaseUrl s) <> " "
        <> show (neo4jDatabase s) <> " "
        <> show (neo4jUserName s) <> " <password>"

-- | One connection. Nothing is sent until a function of the record is called.
data Conn = Conn
  { connSettings :: !Neo4jSettings
  -- ^ The settings the connection was made from.
  , connManager :: !Manager
  -- ^ One shared HTTP client manager, reused by every request.
  , connBase :: !String
  -- ^ The address without a trailing slash, ready for the path of a request.
  }

-- | Make a connection from its settings: one HTTP client manager, with a response
-- timeout of two minutes. Nothing is sent to the instance yet.
newConn :: Neo4jSettings -> IO Conn
newConn settings = do
  manager <- newManager defaultManagerSettings { managerResponseTimeout = responseTimeoutMicro 120000000 }
  pure Conn
    { connSettings = settings
    , connManager = manager
    , connBase = Text.unpack (Text.dropWhileEnd (== '/') (neo4jBaseUrl settings))
    }
