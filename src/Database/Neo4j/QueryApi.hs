{-# LANGUAGE OverloadedStrings #-}
-- | A client for the HTTP Query API (v2) of Neo4j 5.
--
-- The library carries only the transport layer: a connection (address, database,
-- basic authentication and one shared HTTP client manager), parameterised
-- statements, typed values in both directions, the errors of the API as a type,
-- UNWIND row batches, the read-only access mode and explicit transactions. It knows
-- nothing of any particular graph schema.
--
-- Example
--
-- > {-# LANGUAGE OverloadedStrings #-}
-- > import Database.Neo4j.QueryApi
-- >
-- > main :: IO ()
-- > main = do
-- >   let settings = Neo4jSettings
-- >         { neo4jBaseUrl = "http://localhost:7477"
-- >         , neo4jDatabase = "neo4j"
-- >         , neo4jUserName = "neo4j"
-- >         , neo4jSecret = "password"
-- >         }
-- >   conn <- newConn settings
-- >   rows <- query conn "RETURN $n AS n" [("n", ParamInt 1)]
-- >   print rows
--
-- 'queryIn' 'ReadAccess' runs a statement the server must refuse to let write, and
-- 'withTransaction' runs several statements that are committed together or not at all.
module Database.Neo4j.QueryApi
  ( module Database.Neo4j.QueryApi.Connection
  , module Database.Neo4j.QueryApi.Values
  , module Database.Neo4j.QueryApi.Statement
  , module Database.Neo4j.QueryApi.Client
  , module Database.Neo4j.QueryApi.Transaction
  ) where

import Database.Neo4j.QueryApi.Connection
import Database.Neo4j.QueryApi.Values
import Database.Neo4j.QueryApi.Statement
import Database.Neo4j.QueryApi.Client
import Database.Neo4j.QueryApi.Transaction
