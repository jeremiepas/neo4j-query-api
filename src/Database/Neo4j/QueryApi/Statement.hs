{-# LANGUAGE OverloadedStrings #-}
-- | Helpers for building a pure statement body and batching rows.
module Database.Neo4j.QueryApi.Statement
  ( AccessMode (..)
  , statementBody
  , statementBodyIn
  , accessModeText
  , chunksOf
  , unwindRows
  ) where

import qualified Data.Aeson as Aeson
import Data.ByteString.Builder (Builder)
import qualified Data.ByteString.Builder as Builder
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Database.Neo4j.QueryApi.Values (Param(..), renderParam)

-- | The access mode of a statement or of a transaction: what the server lets it do, and
-- where a cluster may route it.
data AccessMode
  = ReadAccess
  -- ^ The server refuses a write, and a cluster may route the work to a reader.
  | WriteAccess
  -- ^ Reads and writes are allowed. This is what the server assumes when no mode is sent.
  deriving (Eq, Show)

-- | The name of an access mode in a request body: the value of the key @accessMode@.
accessModeText :: AccessMode -> Text
accessModeText = \case
  ReadAccess -> "Read"
  WriteAccess -> "Write"

-- | The statement and its parameters, as the first keys of a request body.
statementKeys :: Text -> [(Text, Param)] -> Either Text Builder
statementKeys statement params = do
  rendered <- renderParam (ParamMap params)
  Right ( Builder.stringUtf8 "{\"statement\":"
       <> Builder.lazyByteString (Aeson.encode statement)
       <> Builder.stringUtf8 ",\"parameters\":"
       <> rendered )

-- | One statement body, in the format expected by the HTTP Query API. No access mode is
-- named, so the server applies its default (write).
statementBody :: Text -> [(Text, Param)] -> Either Text ByteString
statementBody statement params = do
  keys <- statementKeys statement params
  Right (Builder.toLazyByteString (keys <> Builder.stringUtf8 "}"))

-- | One statement body that names its access mode (the key @accessMode@).
statementBodyIn :: AccessMode -> Text -> [(Text, Param)] -> Either Text ByteString
statementBodyIn mode statement params = do
  keys <- statementKeys statement params
  Right (Builder.toLazyByteString
           ( keys
          <> Builder.stringUtf8 ",\"accessMode\":"
          <> Builder.lazyByteString (Aeson.encode (accessModeText mode))
          <> Builder.stringUtf8 "}" ))

-- | Split a list into sub‑lists of at most @n@ elements.
chunksOf :: Int -> [a] -> [[a]]
chunksOf n xs
  | n <= 0    = []
  | otherwise = case splitAt n xs of
      (chunk, []) -> [chunk | not (null chunk)]
      (chunk, rest) -> chunk : chunksOf n rest

-- | Prepare the rows parameter for an UNWIND statement.
unwindRows :: [[(Text, Param)]] -> (Text, Param)
unwindRows rows = ("rows", ParamList [ParamMap row | row <- rows])
