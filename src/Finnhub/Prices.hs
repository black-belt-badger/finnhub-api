{-# LANGUAGE OverloadedStrings #-}

-- | Candles and bounded historical tick requests.
module Finnhub.Prices
  ( Market (..), Resolution (..), Bar (..), candles
  , PageRequest (..), TickPage (..), Tick (..), Nbbo (..), BondVenue (..)
  , stockTicks, stockNbbo, bondTicks, PageError (..), nextPage
  ) where

import Control.Applicative (ZipList (..))
import Data.Aeson (FromJSON, Object, withObject, (.:?))
import Data.Aeson.Key (Key)
import Data.Aeson.Types (Parser)
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Finnhub (Operation, QueryValue (..), ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (TypedPayload, textArg, typedGet)

data Market = Stocks | Forex | Crypto deriving (Eq, Show)

data Resolution = Minute | FiveMinutes | FifteenMinutes | ThirtyMinutes | Hour | Daily | Weekly | Monthly
  deriving (Eq, Show)

data Bar = Bar
  { barTime :: Int64, barOpen :: Maybe Scientific, barHigh :: Maybe Scientific
  , barLow :: Maybe Scientific, barClose :: Maybe Scientific, barVolume :: Maybe Scientific
  } deriving (Eq, Show)

-- | Timestamps are Unix seconds. Partial columns remain in the original JSON
-- without producing a typed bar.
candles :: Market -> Text -> Resolution -> Int64 -> Int64 -> Either ValidationError (Operation (TypedPayload [Bar]))
candles market ticker period from to =
  typedGet route [textArg "symbol" ticker, textArg "resolution" resolution, ("from", QueryInteger from), ("to", QueryInteger to)] $
    withObject "candles" $ \obj -> do
      times <- obj .:? "t"
      opens <- column obj "o"
      highs <- column obj "h"
      lows <- column obj "l"
      closes <- column obj "c"
      volumes <- column obj "v"
      pure $ case times of
        Just values | any present [opens, highs, lows, closes] ->
          getZipList (Bar <$> ZipList values <*> opens <*> highs <*> lows <*> closes <*> volumes)
        _ -> []
  where
    route = case market of Stocks -> F.StockCandles; Forex -> F.ForexCandles; Crypto -> F.CryptoCandles
    resolution = case period of
      Minute -> "1"
      FiveMinutes -> "5"
      FifteenMinutes -> "15"
      ThirtyMinutes -> "30"
      Hour -> "60"
      Daily -> "D"
      Weekly -> "W"
      Monthly -> "M"
    present (ZipList (Just _ : _)) = True
    present _ = False

-- Missing columns contribute Nothing, bounded by the timestamp column.
column :: FromJSON a => Object -> Key -> Parser (ZipList (Maybe a))
column obj key = ZipList . maybe (repeat Nothing) (map Just) <$> obj .:? key

data PageRequest = PageRequest
  { pageDate :: Day, pageLimit :: Int64, pageOffset :: Int64
  } deriving (Eq, Show)

data TickPage a = TickPage
  { reportedOffset :: Maybe Int64, reportedCount :: Maybe Int64, reportedTotal :: Maybe Int64
  , tickRows :: [a]
  } deriving (Eq, Show)

-- | Tick timestamps are Unix milliseconds.
data Tick = Tick
  { tickTime :: Int64, tickPrice :: Scientific, tickVolume :: Maybe Scientific
  , tickYield :: Maybe Scientific
  } deriving (Eq, Show)

data Nbbo = Nbbo
  { nbboTime :: Int64, askPrice :: Scientific, bidPrice :: Scientific
  , askSize :: Maybe Scientific, bidSize :: Maybe Scientific
  } deriving (Eq, Show)

data BondVenue = Trace deriving (Eq, Show)

stockTicks :: Text -> PageRequest -> Either ValidationError (Operation (TypedPayload (TickPage Tick)))
stockTicks ticker request = ticks F.StockTick [textArg "symbol" ticker] request

bondTicks :: Text -> BondVenue -> PageRequest -> Either ValidationError (Operation (TypedPayload (TickPage Tick)))
bondTicks isin Trace request = ticks F.BondTick [textArg "isin" isin, textArg "exchange" "trace"] request

stockNbbo :: Text -> PageRequest -> Either ValidationError (Operation (TypedPayload (TickPage Nbbo)))
stockNbbo ticker request = typedGet F.StockNbbo (textArg "symbol" ticker : pageArgs request) $
  withObject "NBBO page" $ \obj -> do
    times <- requiredColumn obj "t"
    asks <- requiredColumn obj "a"
    bids <- requiredColumn obj "b"
    askSizes <- column obj "av"
    bidSizes <- column obj "bv"
    page obj (Nbbo <$> times <*> asks <*> bids <*> askSizes <*> bidSizes)

ticks :: F.RestEndpoint -> [(Text, QueryValue)] -> PageRequest -> Either ValidationError (Operation (TypedPayload (TickPage Tick)))
ticks route args request = typedGet route (args ++ pageArgs request) $
  withObject "tick page" $ \obj -> do
    times <- requiredColumn obj "t"
    prices <- requiredColumn obj "p"
    volumes <- column obj "v"
    yields <- column obj "y"
    page obj (Tick <$> times <*> prices <*> volumes <*> yields)

requiredColumn :: FromJSON a => Object -> Key -> Parser (ZipList a)
requiredColumn obj key = ZipList . maybe [] id <$> obj .:? key

page :: Object -> ZipList a -> Parser (TickPage a)
page obj values = TickPage <$> obj .:? "skip" <*> obj .:? "count" <*> obj .:? "total" <*> pure (getZipList values)

pageArgs :: PageRequest -> [(Text, QueryValue)]
pageArgs request =
  [ ("date", QueryDate (pageDate request))
  , ("limit", QueryInteger (pageLimit request))
  , ("skip", QueryInteger (pageOffset request))
  ]

data PageError = InvalidPageRequest | UnexpectedOffset | InvalidPageCount | RepeatedPage | OffsetOverflow
  deriving (Eq, Show)

-- | Compute one next request. The caller decides when to make it and can
-- cancel each individual request. Supply the previous page to detect replays.
nextPage :: Eq a => PageRequest -> Maybe (TickPage a) -> TickPage a -> Either PageError (Maybe PageRequest)
nextPage request previous current
  | limit < 1 || limit > 25000 || offset < 0 = Left InvalidPageRequest
  | maybe False (/= offset) (reportedOffset current) = Left UnexpectedOffset
  | count > limit || maybe False (/= count) (reportedCount current) = Left InvalidPageCount
  | count > 0 && maybe False ((== tickRows current) . tickRows) previous = Left RepeatedPage
  | count < limit = Right Nothing
  | maybe False ((<= end) . toInteger) (reportedTotal current) = Right Nothing
  | end > toInteger (maxBound :: Int64) = Left OffsetOverflow
  | otherwise = Right (Just request {pageOffset = fromInteger end})
  where
    limit = pageLimit request
    offset = pageOffset request
    count = fromIntegral (length (tickRows current))
    end = toInteger offset + toInteger count
