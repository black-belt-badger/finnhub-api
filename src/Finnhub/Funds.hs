{-# LANGUAGE OverloadedStrings #-}

-- | Fund holdings, country indicator discovery and economic observations.
module Finnhub.Funds
  ( FundIdentifier (..), EtfSnapshot (..), Portfolio (..), Holding (..), etfHoldings, mutualFundHoldings
  , EconomicIndicator (..), EconomicSeries (..), EconomicPoint (..), economicCodes, economicSeries
  ) where

import Data.Aeson (FromJSON (parseJSON), withObject, (.:?))
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Finnhub (Operation, QueryValue (..), ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (TypedPayload, optional, textArg, typedGet)

data FundIdentifier = FundSymbol Text | FundIsin Text | FundSymbolAndIsin Text Text
  deriving (Eq, Show)

-- | Historical dates and current page offsets are distinct query modes.
data EtfSnapshot = Latest | LatestOffset Int64 | SnapshotOn Day
  deriving (Eq, Show)

data Portfolio = Portfolio
  { portfolioSymbol :: Maybe Text
  , portfolioDate :: Maybe Text
  , portfolioReportedHoldings :: Maybe Int64
  , portfolioHoldings :: Maybe [Holding]
  } deriving (Eq, Show)

data Holding = Holding
  { holdingSymbol :: Maybe Text
  , holdingName :: Maybe Text
  , holdingIsin :: Maybe Text
  , holdingCusip :: Maybe Text
  , holdingShares :: Maybe Scientific
  , holdingPercent :: Maybe Scientific
  , holdingValue :: Maybe Scientific
  , holdingAssetType :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON Portfolio where
  parseJSON = withObject "portfolio holdings" $ \obj -> Portfolio
    <$> obj .:? "symbol" <*> obj .:? "atDate" <*> obj .:? "numberOfHoldings" <*> obj .:? "holdings"

instance FromJSON Holding where
  parseJSON = withObject "holding" $ \obj -> Holding
    <$> obj .:? "symbol" <*> obj .:? "name" <*> obj .:? "isin" <*> obj .:? "cusip"
    <*> obj .:? "share" <*> obj .:? "percent" <*> obj .:? "value" <*> obj .:? "assetType"

etfHoldings :: FundIdentifier -> EtfSnapshot -> Either ValidationError (Operation (TypedPayload Portfolio))
etfHoldings fund snapshot = typedGet F.EtfsHoldings (fundArgs fund ++ snapshotArgs) parseJSON
  where
    snapshotArgs = case snapshot of
      Latest -> []
      LatestOffset offset -> [("skip", QueryInteger offset)]
      SnapshotOn day -> [("date", QueryDate day)]

mutualFundHoldings :: FundIdentifier -> Maybe Int64 -> Either ValidationError (Operation (TypedPayload Portfolio))
mutualFundHoldings fund offset =
  typedGet F.MutualFundHoldings (fundArgs fund ++ optional "skip" QueryInteger offset) parseJSON

fundArgs :: FundIdentifier -> [(Text, QueryValue)]
fundArgs fund = case fund of
  FundSymbol ticker -> [textArg "symbol" ticker]
  FundIsin isin -> [textArg "isin" isin]
  FundSymbolAndIsin ticker isin -> [textArg "symbol" ticker, textArg "isin" isin]

data EconomicIndicator = EconomicIndicator
  { indicatorCode :: Maybe Text
  , indicatorCountry :: Maybe Text
  , indicatorName :: Maybe Text
  , indicatorUnit :: Maybe Text
  } deriving (Eq, Show)

data EconomicSeries = EconomicSeries
  { seriesCode :: Maybe Text
  , seriesPoints :: Maybe [EconomicPoint]
  } deriving (Eq, Show)

data EconomicPoint = EconomicPoint
  { economicDate :: Maybe Text
  , economicValue :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON EconomicIndicator where
  parseJSON = withObject "economic series code" $ \obj -> EconomicIndicator
    <$> obj .:? "code" <*> obj .:? "country" <*> obj .:? "name" <*> obj .:? "unit"

instance FromJSON EconomicSeries where
  parseJSON = withObject "economic series" $ \obj -> EconomicSeries <$> obj .:? "code" <*> obj .:? "data"

instance FromJSON EconomicPoint where
  parseJSON = withObject "economic observation" $ \obj -> EconomicPoint <$> obj .:? "date" <*> obj .:? "value"

economicCodes :: Either ValidationError (Operation (TypedPayload [EconomicIndicator]))
economicCodes = typedGet F.EconomicCode [] parseJSON

-- | Supply the exact published series code. Dates and observation spacing
-- are provider data, and missing observations stay missing.
economicSeries :: Text -> Either ValidationError (Operation (TypedPayload EconomicSeries))
economicSeries code = typedGet F.EconomicData [textArg "code" code] parseJSON
