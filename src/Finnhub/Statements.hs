{-# LANGUAGE OverloadedStrings #-}

-- | Standardized statements, earnings estimates, full company profiles and 13F data.
module Finnhub.Statements
  ( Statement (..), StatementPeriod (..), FinancialStatements (..), financialStatements
  , EstimateFrequency (..), EarningsEstimate (..), EarningsEstimates (..), earningsEstimates
  , EmployeeCount (..), FullProfile (..), fullCompanyProfile
  , InstitutionalData (..), InstitutionalReport (..), InstitutionalPosition (..)
  , institutionalPortfolio, institutionalOwnership
  ) where

import Data.Aeson (FromJSON (parseJSON), Object, Value (..), withObject, (.:?))
import Data.Aeson.Key (Key)
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Finnhub (CompanyIdentifier, Operation, QueryValue (..), ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (DateRange, TypedPayload, dateArgs, optional, textArg, typedGet)

data Statement = BalanceSheet | IncomeStatement | CashFlow
  deriving (Eq, Show)

data StatementPeriod = Annual | Quarterly | TrailingTwelveMonths | YearToDate
  deriving (Eq, Show)

-- | Statement line keys, period labels and currency fields remain in the
-- original row objects. Aeson numbers retain decimal precision.
data FinancialStatements = FinancialStatements
  { statementSymbol :: Maybe Text
  , statementRows :: Maybe [Object]
  } deriving (Eq, Show)

financialStatements :: Text -> Statement -> StatementPeriod -> Maybe Bool -> Either ValidationError (Operation (TypedPayload FinancialStatements))
financialStatements ticker statement period preliminary =
  typedGet F.Financials args $ withObject "financial statements" $ \obj ->
    FinancialStatements <$> obj .:? "symbol" <*> obj .:? "financials"
  where
    args = [textArg "symbol" ticker, textArg "statement" statementName, textArg "freq" periodName]
      ++ optional "preliminary" (QueryText . boolName) preliminary
    statementName = case statement of
      BalanceSheet -> "bs"
      IncomeStatement -> "ic"
      CashFlow -> "cf"
    periodName = case period of
      Annual -> "annual"
      Quarterly -> "quarterly"
      TrailingTwelveMonths -> "ttm"
      YearToDate -> "ytd"
    boolName True = "true"
    boolName False = "false"

data EstimateFrequency = AnnualEstimates | QuarterlyEstimates
  deriving (Eq, Show)

data EarningsEstimate = EarningsEstimate
  { estimatePeriod :: Maybe Text
  , estimateYear :: Maybe Int64
  , estimateQuarter :: Maybe Int64
  , estimateAverage :: Maybe Scientific
  , estimateHigh :: Maybe Scientific
  , estimateLow :: Maybe Scientific
  , estimateAnalysts :: Maybe Int64
  } deriving (Eq, Show)

instance FromJSON EarningsEstimate where
  parseJSON = withObject "EPS estimate" $ \obj -> EarningsEstimate
    <$> obj .:? "period" <*> obj .:? "year" <*> obj .:? "quarter"
    <*> obj .:? "epsAvg" <*> obj .:? "epsHigh" <*> obj .:? "epsLow" <*> obj .:? "numberAnalysts"

data EarningsEstimates = EarningsEstimates
  { estimatesSymbol :: Maybe Text
  , estimatesFrequency :: Maybe Text
  , estimatesRows :: Maybe [EarningsEstimate]
  } deriving (Eq, Show)

earningsEstimates :: Text -> Maybe EstimateFrequency -> Either ValidationError (Operation (TypedPayload EarningsEstimates))
earningsEstimates ticker frequency =
  typedGet F.CompanyEpsEstimates (textArg "symbol" ticker : optional "freq" (QueryText . name) frequency) $
    withObject "earnings estimates" $ \obj ->
      EarningsEstimates <$> obj .:? "symbol" <*> obj .:? "freq" <*> obj .:? "data"
  where
    name AnnualEstimates = "annual"
    name QuarterlyEstimates = "quarterly"

data EmployeeCount = EmployeeNumber Scientific | EmployeeText Text deriving (Eq, Show)

instance FromJSON EmployeeCount where
  parseJSON (Number value) = pure (EmployeeNumber value)
  parseJSON (String value) = pure (EmployeeText value)
  parseJSON _ = fail "employee count must be numeric or text"

data FullProfile = FullProfile
  { fullTicker :: Maybe Text
  , fullName :: Maybe Text
  , fullCurrency :: Maybe Text
  , fullEstimateCurrency :: Maybe Text
  , fullEmployeeCount :: Maybe EmployeeCount
  } deriving (Eq, Show)

fullCompanyProfile :: CompanyIdentifier -> Either ValidationError (Operation (TypedPayload FullProfile))
fullCompanyProfile identity = typedGet F.LegacyCompanyProfile args $
  withObject "full company profile" $ \obj -> FullProfile
    <$> obj .:? "ticker" <*> obj .:? "name" <*> obj .:? "currency" <*> obj .:? "estimateCurrency"
    <*> obj .:? "employeeTotal"
  where
    args = [(key, QueryText value) | (key, value) <- F.requestQuery (F.describeRequest (F.companyProfile identity))]

data InstitutionalData = InstitutionalData
  { institutionName :: Maybe Text
  , institutionCik :: Maybe Text
  , institutionSymbol :: Maybe Text
  , institutionCusip :: Maybe Text
  , institutionReports :: Maybe [InstitutionalReport]
  } deriving (Eq, Show)

data InstitutionalReport = InstitutionalReport
  { institutionalReportDate :: Maybe Text
  , institutionalFilingDate :: Maybe Text
  , institutionalPositions :: Maybe [InstitutionalPosition]
  } deriving (Eq, Show)

data InstitutionalPosition = InstitutionalPosition
  { positionSymbol :: Maybe Text
  , positionCusip :: Maybe Text
  , positionCik :: Maybe Text
  , positionName :: Maybe Text
  , positionPutCall :: Maybe Text
  , positionShares :: Maybe Scientific
  , positionValue :: Maybe Scientific
  , positionPercentage :: Maybe Scientific
  , positionChange :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON InstitutionalPosition where
  parseJSON = withObject "institutional position" $ \obj -> InstitutionalPosition
    <$> obj .:? "symbol" <*> obj .:? "cusip" <*> obj .:? "cik" <*> obj .:? "name" <*> obj .:? "putCall"
    <*> obj .:? "share" <*> obj .:? "value" <*> obj .:? "percentage" <*> obj .:? "change"

institutionalPortfolio :: Text -> DateRange -> Either ValidationError (Operation (TypedPayload InstitutionalData))
institutionalPortfolio cik range = institutional F.InstitutionalPortfolio "portfolio" [textArg "cik" cik] range

institutionalOwnership :: Text -> Text -> DateRange -> Either ValidationError (Operation (TypedPayload InstitutionalData))
institutionalOwnership ticker cusip range =
  institutional F.InstitutionalOwnership "ownership" [textArg "symbol" ticker, textArg "cusip" cusip] range

institutional :: F.RestEndpoint -> Key -> [(Text, QueryValue)] -> DateRange -> Either ValidationError (Operation (TypedPayload InstitutionalData))
institutional route positions args range = typedGet route (args ++ dateArgs range) $
  withObject "institutional holdings" $ \obj -> InstitutionalData
    <$> obj .:? "name" <*> obj .:? "cik" <*> obj .:? "symbol" <*> obj .:? "cusip"
    <*> (obj .:? "data" >>= traverse (traverse report))
  where
    report = withObject "institutional report" $ \obj -> InstitutionalReport
      <$> obj .:? "reportDate" <*> obj .:? "filingDate" <*> obj .:? positions
