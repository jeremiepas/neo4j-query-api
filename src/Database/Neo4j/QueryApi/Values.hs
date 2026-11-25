{-# LANGUAGE OverloadedStrings #-}
-- | Typed values in both directions: a parameter holds what is sent to the instance,
-- a cell holds what comes back, and both can hold a text, a number, a boolean,
-- a list and a map. The float @1.0@ and the integer @1@ differ.
module Database.Neo4j.QueryApi.Values
  ( Param (..)
  , Cell (..)
  , renderParam
  , decodeCell
  ) where

import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.ByteString.Builder (Builder, intDec, string7, lazyByteString)
import Data.Foldable (toList)
import Data.List (intersperse)
import Data.Scientific (isInteger, toBoundedInteger, toRealFloat)
import Data.Text (Text, unpack)
import Text.Read (readMaybe)

-- | A parameter, in plain JSON. The integer @1@ and the float @1.0@ differ by their
-- decimal point, which is what the API reads.
data Param
  = ParamStr Text
  | ParamInt Int
  | ParamFloat Double
  | ParamBool Bool
  | ParamList [Param]
  | ParamMap [(Text, Param)]
  deriving (Eq, Show)

-- | A value that comes back from a statement.
data Cell
  = CStr Text
  | CInt Int
  | CFloat Double
  | CBool Bool
  | CList [Cell]
  | CMap [(Text, Cell)]
  | CNull
  deriving (Eq, Show)

-- | A text as one JSON string, ready for the body of a request.
jsonText :: Text -> Builder
jsonText t = lazyByteString (Aeson.encode (Aeson.String t))

-- | Render one parameter as plain JSON. @NaN@ and the infinities are not JSON, so a
-- float that holds one cannot be sent.
renderParam :: Param -> Either Text Builder
renderParam = \case
  ParamStr t -> Right (jsonText t)
  ParamInt n -> Right (intDec n)
  ParamFloat d
    | isNaN d || isInfinite d -> Left "a float property is NaN or infinite, which the HTTP API cannot carry"
    | otherwise -> Right (string7 (show d))
  ParamBool b -> Right (if b then "true" else "false")
  ParamList xs -> list (map renderParam xs)
  ParamMap kvs -> object (map (\(k, v) -> ((jsonText k <> ":") <>) <$> renderParam v) kvs)
  where
    list es = do
      bs <- sequence es
      Right ("[" <> mconcat (intersperse "," bs) <> "]")
    object es = do
      bs <- sequence es
      Right ("{" <> mconcat (intersperse "," bs) <> "}")

-- | One value of an answer, as a cell. Both the plain JSON shapes and the typed
-- shapes (@$type@ with @_value@) of the Query API are read.
decodeCell :: Aeson.Value -> Either Text Cell
decodeCell = \case
  Aeson.Object o
    | Just (Aeson.String t) <- KeyMap.lookup "$type" o -> typedCell t (KeyMap.lookup "_value" o)
  Aeson.String t -> Right (CStr t)
  Aeson.Number n
    | isInteger n -> case toBoundedInteger n of
        Just i -> Right (CInt i)
        Nothing -> Left "an integer the instance sent is too large for Int"
    | otherwise -> Right (CFloat (toRealFloat n))
  Aeson.Bool b -> Right (CBool b)
  Aeson.Array xs -> CList <$> traverse decodeCell (toList xs)
  Aeson.Object o -> CMap <$> traverse (\(k, v) -> (,) (Key.toText k) <$> decodeCell v) (KeyMap.toList o)
  Aeson.Null -> Right CNull

-- | A typed value: @$type@ names the kind, @_value@ holds it.
typedCell :: Text -> Maybe Aeson.Value -> Either Text Cell
typedCell t value = case (t, value) of
  ("String", Just (Aeson.String s)) -> Right (CStr s)
  ("Integer", Just (Aeson.String s)) -> maybe (Left "an integer that is not one") (Right . CInt) (readMaybe (unpack s))
  ("Integer", Just (Aeson.Number n)) -> maybe (Left "an integer that is not one") (Right . CInt) (toBoundedInteger n)
  ("Float", Just (Aeson.String s)) -> maybe (Left "a float that is not one") (Right . CFloat) (readMaybe (unpack s))
  ("Float", Just (Aeson.Number n)) -> Right (CFloat (toRealFloat n))
  ("Boolean", Just (Aeson.Bool b)) -> Right (CBool b)
  ("List", Just (Aeson.Array xs)) -> CList <$> traverse decodeCell (toList xs)
  ("Map", Just (Aeson.Object o)) -> CMap <$> traverse (\(k, v) -> (,) (Key.toText k) <$> decodeCell v) (KeyMap.toList o)
  ("Null", _) -> Right CNull
  _ -> Left ("a value of type " <> t <> " is not one the library holds")
