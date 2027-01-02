{-# LANGUAGE OverloadedStrings #-}

module Finnhub.MarketData
  ( StockBidAsk (..)
  , StockSplit (..)
  , BasicDividend (..)
  , BasicDividends (..)
  , ForexRates (..)
  , CryptoProfile (..)
  , ChartPatterns (..)
  , SupportResistance (..)
  , SignalCount (..)
  , TechnicalAnalysis (..)
  , Trend (..)
  , AggregateIndicator (..)
  , BondProfile (..)
  , BondPrices (..)
  , BondYieldPoint (..)
  , BondYieldCurve (..)
  , TechnicalIndicator (..)
  , stockBidAsk
  , stockSplits
  , basicDividends
  , forexRates
  , cryptoProfile
  , patternRecognition
  , supportResistance
  , aggregateIndicator
  , bondProfile
  , bondPrice
  , bondYieldCurve
  , technicalIndicator
  ) where

import Data.Aeson (Value, FromJSON (parseJSON), withObject, (.:?), Object)
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Finnhub (Operation, QueryValue (..), ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (TypedPayload, typedGet, typedOperation)
import qualified Data.Aeson.Key as Key
import Data.Aeson.Types (Parser)

data StockBidAsk = StockBidAsk
  { stockBidAskBid :: Maybe Scientific
  , stockBidAskAsk :: Maybe Scientific
  , stockBidAskBidVolume :: Maybe Scientific
  , stockBidAskAskVolume :: Maybe Scientific
  , stockBidAskTimestampMillis :: Maybe Int64
  } deriving (Eq, Show)

instance FromJSON StockBidAsk where
  parseJSON = withObject "StockBidAsk" $ \fields ->
    StockBidAsk <$> fields .:? "b"
    <*> fields .:? "a"
    <*> fields .:? "bv"
    <*> fields .:? "av"
    <*> fields .:? "t"

data StockSplit = StockSplit
  { stockSplitSymbol :: Maybe Text
  , stockSplitDate :: Maybe Text
  , stockSplitFromFactor :: Maybe Scientific
  , stockSplitToFactor :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON StockSplit where
  parseJSON = withObject "StockSplit" $ \fields ->
    StockSplit <$> fields .:? "symbol"
    <*> fields .:? "date"
    <*> fields .:? "fromFactor"
    <*> fields .:? "toFactor"

data BasicDividend = BasicDividend
  { basicDividendExDate :: Maybe Text
  , basicDividendAmount :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON BasicDividend where
  parseJSON = withObject "BasicDividend" $ \fields ->
    BasicDividend <$> fields .:? "exDate"
    <*> fields .:? "amount"

data BasicDividends = BasicDividends
  { basicDividendsSymbol :: Maybe Text
  , basicDividendsData :: Maybe [BasicDividend]
  } deriving (Eq, Show)

instance FromJSON BasicDividends where
  parseJSON = withObject "BasicDividends" $ \fields ->
    BasicDividends <$> fields .:? "symbol"
    <*> fields .:? "data"

data ForexRates = ForexRates
  { forexRatesBase :: Maybe Text
  , forexRatesQuote :: Maybe Object
  } deriving (Eq, Show)

instance FromJSON ForexRates where
  parseJSON = withObject "ForexRates" $ \fields ->
    ForexRates <$> fields .:? "base"
    <*> fields .:? "quote"

data CryptoProfile = CryptoProfile
  { cryptoProfileName :: Maybe Text
  , cryptoProfileLongName :: Maybe Text
  , cryptoProfileDescription :: Maybe Text
  , cryptoProfileWebsite :: Maybe Text
  , cryptoProfileMarketCap :: Maybe Scientific
  , cryptoProfileTotalSupply :: Maybe Scientific
  , cryptoProfileMaxSupply :: Maybe Scientific
  , cryptoProfileCirculatingSupply :: Maybe Scientific
  , cryptoProfileLaunchDate :: Maybe Text
  , cryptoProfileProofType :: Maybe Text
  , cryptoProfileLogo :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON CryptoProfile where
  parseJSON = withObject "CryptoProfile" $ \fields ->
    CryptoProfile <$> fields .:? "name"
    <*> fields .:? "longName"
    <*> fields .:? "description"
    <*> fields .:? "website"
    <*> fields .:? "marketCap"
    <*> fields .:? "totalSupply"
    <*> fields .:? "maxSupply"
    <*> fields .:? "circulatingSupply"
    <*> fields .:? "launchDate"
    <*> fields .:? "proofType"
    <*> fields .:? "logo"

data ChartPatterns = ChartPatterns
  { chartPatternsPoints :: Maybe [Object]
  } deriving (Eq, Show)

instance FromJSON ChartPatterns where
  parseJSON = withObject "ChartPatterns" $ \fields ->
    ChartPatterns <$> fields .:? "points"

data SupportResistance = SupportResistance
  { supportResistanceLevels :: Maybe [Scientific]
  } deriving (Eq, Show)

instance FromJSON SupportResistance where
  parseJSON = withObject "SupportResistance" $ \fields ->
    SupportResistance <$> fields .:? "levels"

data SignalCount = SignalCount
  { signalCountBuy :: Maybe Int64
  , signalCountNeutral :: Maybe Int64
  , signalCountSell :: Maybe Int64
  } deriving (Eq, Show)

instance FromJSON SignalCount where
  parseJSON = withObject "SignalCount" $ \fields ->
    SignalCount <$> fields .:? "buy"
    <*> fields .:? "neutral"
    <*> fields .:? "sell"

data TechnicalAnalysis = TechnicalAnalysis
  { technicalAnalysisCount :: Maybe SignalCount
  , technicalAnalysisSignal :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON TechnicalAnalysis where
  parseJSON = withObject "TechnicalAnalysis" $ \fields ->
    TechnicalAnalysis <$> fields .:? "count"
    <*> fields .:? "signal"

data Trend = Trend
  { trendAdx :: Maybe Scientific
  , trendTrending :: Maybe Bool
  } deriving (Eq, Show)

instance FromJSON Trend where
  parseJSON = withObject "Trend" $ \fields ->
    Trend <$> fields .:? "adx"
    <*> fields .:? "trending"

data AggregateIndicator = AggregateIndicator
  { aggregateIndicatorTechnicalAnalysis :: Maybe TechnicalAnalysis
  , aggregateIndicatorTrend :: Maybe Trend
  } deriving (Eq, Show)

instance FromJSON AggregateIndicator where
  parseJSON = withObject "AggregateIndicator" $ \fields ->
    AggregateIndicator <$> fields .:? "technicalAnalysis"
    <*> fields .:? "trend"

data BondProfile = BondProfile
  { bondProfileIsin :: Maybe Text
  , bondProfileCusip :: Maybe Text
  , bondProfileFigi :: Maybe Text
  , bondProfileCoupon :: Maybe Scientific
  , bondProfileMaturityDate :: Maybe Text
  , bondProfileOfferingPrice :: Maybe Scientific
  , bondProfileIssueDate :: Maybe Text
  , bondProfileBondType :: Maybe Text
  , bondProfileDebtType :: Maybe Text
  , bondProfileAmountOutstanding :: Maybe Scientific
  , bondProfilePaymentFrequency :: Maybe Text
  , bondProfileCallable :: Maybe Bool
  , bondProfileCouponType :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON BondProfile where
  parseJSON = withObject "BondProfile" $ \fields ->
    BondProfile <$> fields .:? "isin"
    <*> fields .:? "cusip"
    <*> fields .:? "figi"
    <*> fields .:? "coupon"
    <*> fields .:? "maturityDate"
    <*> fields .:? "offeringPrice"
    <*> fields .:? "issueDate"
    <*> fields .:? "bondType"
    <*> fields .:? "debtType"
    <*> fields .:? "amountOutstanding"
    <*> fields .:? "paymentFrequency"
    <*> fields .:? "callable"
    <*> fields .:? "couponType"

data BondPrices = BondPrices
  { bondPricesClose :: Maybe [Scientific]
  , bondPricesTimestampSeconds :: Maybe [Int64]
  , bondPricesStatus :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON BondPrices where
  parseJSON = withObject "BondPrices" $ \fields ->
    BondPrices <$> fields .:? "c"
    <*> fields .:? "t"
    <*> fields .:? "s"

data BondYieldPoint = BondYieldPoint
  { bondYieldPointDate :: Maybe Text
  , bondYieldPointValue :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON BondYieldPoint where
  parseJSON = withObject "BondYieldPoint" $ \fields ->
    BondYieldPoint <$> fields .:? "d"
    <*> fields .:? "v"

data BondYieldCurve = BondYieldCurve
  { bondYieldCurveCode :: Maybe Text
  , bondYieldCurveData :: Maybe [BondYieldPoint]
  } deriving (Eq, Show)

instance FromJSON BondYieldCurve where
  parseJSON = withObject "BondYieldCurve" $ \fields ->
    BondYieldCurve <$> fields .:? "code"
    <*> fields .:? "data"

data TechnicalIndicator = TechnicalIndicator
  { technicalIndicatorTimestampSeconds :: Maybe [Int64]
  , technicalIndicatorOpen :: Maybe [Scientific]
  , technicalIndicatorHigh :: Maybe [Scientific]
  , technicalIndicatorLow :: Maybe [Scientific]
  , technicalIndicatorClose :: Maybe [Scientific]
  , technicalIndicatorVolume :: Maybe [Scientific]
  , technicalIndicatorStatus :: Maybe Text
  , technicalIndicatorValues :: Maybe [Scientific]
  } deriving (Eq, Show)

instance FromJSON TechnicalIndicator where
  parseJSON = withObject "TechnicalIndicator" $ \fields ->
    TechnicalIndicator <$> fields .:? "t"
    <*> fields .:? "o"
    <*> fields .:? "h"
    <*> fields .:? "l"
    <*> fields .:? "c"
    <*> fields .:? "v"
    <*> fields .:? "s"
    <*> pure Nothing

stockBidAsk :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload StockBidAsk))
stockBidAsk args = typedGet F.StockBidask args parseJSON

stockSplits :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload [StockSplit]))
stockSplits args = typedGet F.StockSplits args parseJSON

basicDividends :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload BasicDividends))
basicDividends args = typedGet F.StockBasicDividends args parseJSON

forexRates :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload ForexRates))
forexRates args = typedGet F.ForexRates args parseJSON

cryptoProfile :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload CryptoProfile))
cryptoProfile args = typedGet F.CryptoProfile args parseJSON

patternRecognition :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload ChartPatterns))
patternRecognition args = typedGet F.PatternRecognition args parseJSON

supportResistance :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload SupportResistance))
supportResistance args = typedGet F.SupportResistance args parseJSON

aggregateIndicator :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload AggregateIndicator))
aggregateIndicator args = typedGet F.AggregateIndicator args parseJSON

bondProfile :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload BondProfile))
bondProfile args = typedGet F.BondProfile args parseJSON

bondPrice :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload BondPrices))
bondPrice args = typedGet F.BondPrice args parseJSON

bondYieldCurve :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload BondYieldCurve))
bondYieldCurve args = typedGet F.BondYieldCurve args parseJSON

technicalIndicator :: [(Text, QueryValue)] -> [(Text, Text)] -> Either ValidationError (Operation (TypedPayload TechnicalIndicator))
technicalIndicator args options = typedOperation (parseIndicator (lookup "indicator" args)) <$> F.technicalIndicatorWithOptions args options

-- The selected indicator names its own column in the JSON reply.
parseIndicator :: Maybe QueryValue -> Value -> Parser TechnicalIndicator
parseIndicator input raw = do
  base <- parseJSON raw
  values <- withObject "indicator" (\fields -> case input of
    Just (QueryText name) -> fields .:? Key.fromText name
    _ -> pure Nothing) raw
  pure base {technicalIndicatorValues = values}
