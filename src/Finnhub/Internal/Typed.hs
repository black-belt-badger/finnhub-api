{-# LANGUAGE OverloadedStrings #-}

module Finnhub.Internal.Typed
  ( TypedPayload, typedValue, typedJSON, typedGet, textArg, optional, DateRange (..), dateArgs
  ) where

import Data.Aeson (Value)
import Data.Aeson.Types (Parser)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Finnhub.Internal.Operation (Operation, ValidationError, projectOperation)
import Finnhub.Internal.Rest (QueryValue (..), RestEndpoint, restOperation, restPayloadJSON)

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
typedGet route args parse = projectOperation project <$> restOperation route args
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
