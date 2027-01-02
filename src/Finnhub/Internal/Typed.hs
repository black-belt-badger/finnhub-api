{-# LANGUAGE OverloadedStrings #-}

module Finnhub.Internal.Typed
  ( TypedPayload, typedValue, typedJSON, typedGet, typedOperation, textArg, optional, DateRange (..), dateArgs, SymbolRows (..)
  ) where

import Data.Aeson (FromJSON (parseJSON), Value, withObject, (.:?))
import Data.Aeson.Types (Parser)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Finnhub.Internal.Operation (Operation, ValidationError, projectOperation)
import Finnhub.Internal.Rest (QueryValue (..), RestEndpoint, RestPayload, restOperation, restPayloadJSON)

-- | A typed view and the original validated JSON. The JSON retains fields
-- that the typed view does not name, including explicit nulls.
data TypedPayload a = TypedPayload
  { typedValue :: a
  , typedJSON :: Value
  } deriving (Eq, Show)

typedGet
  :: RestEndpoint
  -> [(Text, QueryValue)]
  -> (Value -> Parser a)
  -> Either ValidationError (Operation (TypedPayload a))
typedGet route args parse = typedOperation parse <$> restOperation route args

typedOperation :: (Value -> Parser a) -> Operation RestPayload -> Operation (TypedPayload a)
typedOperation parse = projectOperation project
  where
    project payload =
      let raw = restPayloadJSON payload
      in TypedPayload <$> parse raw <*> pure raw

textArg :: Text -> Text -> (Text, QueryValue)
textArg key value = (key, QueryText value)

optional :: Text -> (a -> QueryValue) -> Maybe a -> [(Text, QueryValue)]
optional key wrap = maybe [] (\value -> [(key, wrap value)])

-- | Start and end dates supplied to a range query. The operation validates
-- ordering and the supported calendar years.
data DateRange = DateRange Day Day
  deriving (Eq, Show)

dateArgs :: DateRange -> [(Text, QueryValue)]
dateArgs (DateRange from to) = [("from", QueryDate from), ("to", QueryDate to)]

-- | A provider envelope with an optional symbol and an optional row list.
-- A present empty list and an absent or null list remain distinguishable.
data SymbolRows a = SymbolRows
  { rowsSymbol :: Maybe Text
  , rows :: Maybe [a]
  } deriving (Eq, Show)

instance FromJSON a => FromJSON (SymbolRows a) where
  parseJSON = withObject "symbol rows" $ \obj -> SymbolRows <$> obj .:? "symbol" <*> obj .:? "data"
