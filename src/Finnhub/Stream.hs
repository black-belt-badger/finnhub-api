{-# LANGUAGE OverloadedStrings #-}

-- | Pure WebSocket commands and incoming trade frames.
module Finnhub.Stream
  ( Subscription, tradeSubscription, subscriptionSymbol
  , Command (..), encodeCommand
  , Trade (..), StreamEvent (..), StreamFrame (..), FrameError (..), decodeFrame
  ) where

import Data.Aeson (Object, eitherDecodeStrict', encode, object,
                   withObject, (.:), (.:?), (.=))
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as Lazy
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Finnhub.Internal.Operation (ValidationError, checkedText)

newtype Subscription = TradeSubscription { subscriptionSymbol :: Text }
  deriving (Eq, Ord, Show)

tradeSubscription :: Text -> Either ValidationError Subscription
tradeSubscription = fmap TradeSubscription . checkedText "symbol"

data Command = Subscribe Subscription | Unsubscribe Subscription
  deriving (Eq, Show)

encodeCommand :: Command -> ByteString
encodeCommand command = Lazy.toStrict (encode (object
  ["type" .= action, "symbol" .= subscriptionSymbol subscription]))
  where
    (action, subscription) = case command of
      Subscribe target -> ("subscribe" :: Text, target)
      Unsubscribe target -> ("unsubscribe", target)

data Trade = Trade
  { tradeSymbol :: Text
  , tradePrice :: Scientific
  , tradeTimestampMillis :: Int64
  , tradeVolume :: Scientific
  , tradeConditions :: Maybe [Text]
  , tradeFields :: Object
  } deriving (Eq, Show)

data StreamEvent
  = TradeBatch [Trade]
  | Heartbeat
  | ProviderStreamError (Maybe Text)
  | UnknownEvent Text
  deriving (Eq, Show)

data StreamFrame = StreamFrame
  { frameEvent :: StreamEvent
  , frameFields :: Object
  } deriving (Eq, Show)

-- | These diagnostics carry no raw input bytes. Inspect a successful
-- 'StreamFrame' explicitly to access provider-supplied fields.
data FrameError = InvalidFrameJSON | InvalidFrameShape
  deriving (Eq, Show)

decodeFrame :: ByteString -> Either FrameError StreamFrame
decodeFrame bytes = do
  value <- either (const (Left InvalidFrameJSON)) Right (eitherDecodeStrict' bytes)
  either (const (Left InvalidFrameShape)) Right (parseEither parseFrame value)
  where
    parseFrame = withObject "stream frame" $ \fields -> do
      tag <- fields .: "type"
      event <- case tag of
        "trade" -> TradeBatch <$> (fields .: "data" >>= traverse parseTrade)
        "ping" -> pure Heartbeat
        "error" -> ProviderStreamError <$> fields .:? "msg"
        _ -> pure (UnknownEvent tag)
      pure (StreamFrame event fields)

    parseTrade = withObject "trade" $ \row -> Trade
      <$> row .: "s" <*> row .: "p" <*> row .: "t" <*> row .: "v"
      <*> row .:? "c" <*> pure row
