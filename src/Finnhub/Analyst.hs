{-# LANGUAGE OverloadedStrings #-}

module Finnhub.Analyst
  ( EstimateMetric (..)
  , EstimatePoint (..)
  , AnalystEstimates (..)
  , analystEstimates
  , PriceTarget (..)
  , PriceTargetHistory (..)
  , AnalystRevision (..)
  , priceTarget
  , historicalPriceTargets
  , analystRevisions
  ) where

import Data.Aeson (FromJSON (parseJSON), withObject, (.:?))
import qualified Data.Aeson.Key as Key
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Finnhub (Operation, QueryValue, ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (TypedPayload, typedGet)

data PriceTarget = PriceTarget
  { priceTargetSymbol :: Maybe Text
  , priceTargetTargetHigh :: Maybe Scientific
  , priceTargetTargetLow :: Maybe Scientific
  , priceTargetTargetMean :: Maybe Scientific
  , priceTargetTargetMedian :: Maybe Scientific
  , priceTargetNumberAnalysts :: Maybe Int64
  , priceTargetLastUpdated :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON PriceTarget where
  parseJSON = withObject "PriceTarget" $ \fields ->
    PriceTarget <$> fields .:? "symbol"
    <*> fields .:? "targetHigh"
    <*> fields .:? "targetLow"
    <*> fields .:? "targetMean"
    <*> fields .:? "targetMedian"
    <*> fields .:? "numberAnalysts"
    <*> fields .:? "lastUpdated"

data PriceTargetHistory = PriceTargetHistory
  { priceTargetHistorySymbol :: Maybe Text
  , priceTargetHistoryData :: Maybe [PriceTarget]
  } deriving (Eq, Show)

instance FromJSON PriceTargetHistory where
  parseJSON = withObject "PriceTargetHistory" $ \fields ->
    PriceTargetHistory <$> fields .:? "symbol"
    <*> fields .:? "data"

data AnalystRevision = AnalystRevision
  { analystRevisionSymbol :: Maybe Text
  , analystRevisionGradeTime :: Maybe Int64
  , analystRevisionFromGrade :: Maybe Text
  , analystRevisionToGrade :: Maybe Text
  , analystRevisionCompany :: Maybe Text
  , analystRevisionAction :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON AnalystRevision where
  parseJSON = withObject "AnalystRevision" $ \fields ->
    AnalystRevision <$> fields .:? "symbol"
    <*> fields .:? "gradeTime"
    <*> fields .:? "fromGrade"
    <*> fields .:? "toGrade"
    <*> fields .:? "company"
    <*> fields .:? "action"

priceTarget :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload PriceTarget))
priceTarget args = typedGet F.PriceTarget args parseJSON

historicalPriceTargets :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload PriceTargetHistory))
historicalPriceTargets args = typedGet F.HistoricalPriceTarget args parseJSON

analystRevisions :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload [AnalystRevision]))
analystRevisions args = typedGet F.UpgradeDowngrade args parseJSON

-- | Each series has its own metric and provider field prefix. The response
-- does not guarantee a common currency or unit across series.
data EstimateMetric
  = Revenue | EBITDA | EBIT | NetIncome | PretaxIncome | GrossIncome
  | DividendPerShare | FreeCashFlow | CapitalExpenditure | OperatingCashFlow
  deriving (Bounded, Enum, Eq, Show)

data AnalystEstimates = AnalystEstimates
  { estimateMetric :: EstimateMetric
  , analystEstimatesSymbol :: Maybe Text
  , analystEstimatesFrequency :: Maybe Text
  , analystEstimatesRows :: Maybe [EstimatePoint]
  } deriving (Eq, Show)

data EstimatePoint = EstimatePoint
  { estimatePeriod :: Maybe Text
  , estimateYear :: Maybe Int64
  , estimateQuarter :: Maybe Int64
  , estimateAverage :: Maybe Scientific
  , estimateHigh :: Maybe Scientific
  , estimateLow :: Maybe Scientific
  , estimateAnalystCount :: Maybe Int64
  } deriving (Eq, Show)

analystEstimates
  :: EstimateMetric -> [(Text, QueryValue)]
  -> Either ValidationError (Operation (TypedPayload AnalystEstimates))
analystEstimates metric args = typedGet endpoint args $
  withObject "analyst estimates" $ \fields -> do
    rows <- fields .:? "data" >>= traverse (traverse parsePoint)
    AnalystEstimates metric <$> fields .:? "symbol" <*> fields .:? "freq" <*> pure rows
  where
    parsePoint = withObject "analyst estimate" $ \row ->
      EstimatePoint <$> row .:? "period" <*> row .:? "year" <*> row .:? "quarter"
        <*> row .:? key "Avg" <*> row .:? key "High" <*> row .:? key "Low"
        <*> row .:? "numberAnalysts"
    key = Key.fromText . (prefix <>)
    (endpoint, prefix) = case metric of
      Revenue -> (F.CompanyRevenueEstimates, "revenue")
      EBITDA -> (F.CompanyEbitdaEstimates, "ebitda")
      EBIT -> (F.CompanyEbitEstimates, "ebit")
      NetIncome -> (F.CompanyNetIncomeEstimates, "netIncome")
      PretaxIncome -> (F.CompanyPretaxIncomeEstimates, "pretaxIncome")
      GrossIncome -> (F.CompanyGrossIncomeEstimates, "grossIncome")
      DividendPerShare -> (F.CompanyDpsEstimates, "dps")
      FreeCashFlow -> (F.CompanyFcfEstimates, "fcf")
      CapitalExpenditure -> (F.CompanyCapexEstimates, "capex")
      OperatingCashFlow -> (F.CompanyOcfEstimates, "ocf")
