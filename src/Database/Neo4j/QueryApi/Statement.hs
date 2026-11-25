{-# LANGUAGE OverloadedStrings #-}
-- | Helpers for building a pure statement body and batching rows.
module Database.Neo4j.QueryApi.Statement
  ( statementBody
  , chunksOf
  , unwindRows
  ) where

import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Builder as Builder
import Data.ByteString.Lazy (ByteString)
import Data.Text (Text)
import Database.Neo4j.QueryApi.Values (Param(..), renderParam)

-- | One statement body, in the format expected by the HTTP Query API.
statementBody :: Text -> [(Text, Param)] -> Either Text ByteString
statementBody statement params = do
  rendered <- renderParam (ParamMap params)
  Right (Builder.toLazyByteString
           ( Builder.stringUtf8 "{\"statement\":"
            <> Builder.lazyByteString (Aeson.encode statement)
            <> Builder.stringUtf8 ",\"parameters\":"
            <> rendered
            <> Builder.stringUtf8 "}") )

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
