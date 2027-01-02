{-# LANGUAGE OverloadedStrings #-}

-- | Pure WebSocket commands and incoming market-data frames.
module Finnhub.Stream
  ( Subscription, tradeSubscription, newsSubscription, pressReleaseSubscription
  , subscriptionSymbol, subscriptionFamily
  , StreamFamily (..), StreamAccess (..), streamAccess
  , Command (..), encodeCommand
  , Trade (..), NewsItem (..), PressRelease (..), StreamEvent (..), StreamFrame (..), FrameError (..), decodeFrame
  ) where

import Data.Aeson (Object, Value (Null), eitherDecodeStrict', encode, object,
                   withObject, (.:), (.:?), (.=))
import qualified Data.Aeson.KeyMap as Fields
import Data.Aeson.Types (parseEither)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as Lazy
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Finnhub.Internal.Operation (ValidationError (InvalidInput), checkedText)

data StreamFamily = Trades | News | PressReleases
  deriving (Eq, Ord, Show)

data StreamAccess = TradeAccessDependsOnVenue | PremiumNews | EnterprisePress
  deriving (Eq, Show)

-- | Public documentation describes the access needed for each family.
-- Actual access depends on the account and market.
streamAccess :: StreamFamily -> StreamAccess
streamAccess family = case family of
  Trades -> TradeAccessDependsOnVenue
  News -> PremiumNews
  PressReleases -> EnterprisePress

data Subscription = Subscription
  { subscriptionFamily :: StreamFamily
  , subscriptionSymbol :: Text
  } deriving (Eq, Ord, Show)

tradeSubscription, newsSubscription, pressReleaseSubscription :: Text -> Either ValidationError Subscription
tradeSubscription = subscription Trades
newsSubscription = subscription News
pressReleaseSubscription = subscription PressReleases

subscription :: StreamFamily -> Text -> Either ValidationError Subscription
subscription family value = do
  clean <- checkedText "symbol" value
  if any (`Text.isSuffixOf` clean) ["-news", "-pr"]
    then Left (InvalidInput "symbol")
    else Right (Subscription family clean)

wireSymbol :: Subscription -> Text
wireSymbol target = subscriptionSymbol target <> case subscriptionFamily target of
  Trades -> ""
  News -> "-news"
  PressReleases -> "-pr"

data Command = Subscribe Subscription | Unsubscribe Subscription
  deriving (Eq, Show)

encodeCommand :: Command -> ByteString
encodeCommand command = Lazy.toStrict (encode (object
  ["type" .= action, "symbol" .= wireSymbol target]))
  where
    (action, target) = case command of
      Subscribe sub -> ("subscribe" :: Text, sub)
      Unsubscribe sub -> ("unsubscribe", sub)

data Trade = Trade
  { tradeSymbol :: Text
  , tradePrice :: Scientific
  , tradeTimestampMillis :: Int64
  , tradeVolume :: Scientific
  , tradeConditions :: Maybe [Text]
  , tradeFields :: Object
  } deriving (Eq, Show)

data NewsItem = NewsItem
  { newsId :: Maybe Int64
  , newsUrlId :: Maybe Int64
  , newsTimestampSeconds :: Maybe Int64
  , newsHeadline :: Maybe Text
  , newsRelated :: Maybe Text
  , newsCategory :: Maybe Text
  , newsSource :: Maybe Text
  , newsSummary :: Maybe Text
  , newsUrl :: Maybe Text
  , newsImageUrl :: Maybe Text
  , newsFields :: Object
  } deriving (Eq, Show)

data PressRelease = PressRelease
  { pressTimestampSeconds :: Maybe Int64
  , pressHeadline :: Maybe Text
  , pressSymbols :: Maybe Text
  , pressFullTextUrl :: Maybe Text
  , pressUrl :: Maybe Text
  , pressFields :: Object
  } deriving (Eq, Show)

data StreamEvent
  = TradeBatch [Trade]
  | NewsBatch [NewsItem]
  | PressReleaseBatch [PressRelease]
  -- | A news-tagged frame that does not identify a single family. Inspect
  -- 'frameFields' to recover the raw payload when using the pure codec.
  | AmbiguousNews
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
        "news" -> do
          items <- (fields .: "data") >>= traverse (withObject "news item" pure)
          news <- traverse parseNews items
          releases <- traverse parsePress items
          pure $ case items of
            [] -> AmbiguousNews
            _ | all newsOnly items -> NewsBatch news
              | all pressOnly items -> PressReleaseBatch releases
              | otherwise -> AmbiguousNews
        "pr" -> PressReleaseBatch <$> (fields .: "data" >>= traverse (withObject "press release" parsePress))
        "ping" -> pure Heartbeat
        "error" -> ProviderStreamError <$> fields .:? "msg"
        _ -> pure (UnknownEvent tag)
      pure (StreamFrame event fields)

    parseTrade = withObject "trade" $ \row -> Trade
      <$> row .: "s" <*> row .: "p" <*> row .: "t" <*> row .: "v"
      <*> row .:? "c" <*> pure row

    parseNews row = NewsItem
      <$> row .:? "id" <*> row .:? "urlId" <*> row .:? "datetime" <*> row .:? "headline"
      <*> row .:? "related" <*> row .:? "category" <*> row .:? "source" <*> row .:? "summary"
      <*> row .:? "url" <*> row .:? "image" <*> pure row

    parsePress row = PressRelease
      <$> row .:? "datetime" <*> row .:? "headline" <*> row .:? "symbol"
      <*> row .:? "fullText" <*> row .:? "url" <*> pure row

    newsOnly row = newsHint row && not (pressHint row)
    pressOnly row = pressHint row && not (newsHint row)
    newsHint = hasValue ["id", "urlId", "related", "category", "image", "source", "summary"]
    pressHint = hasValue ["symbol", "fullText"]
    hasValue keys row = any (maybe False (/= Null) . flip Fields.lookup row) keys
