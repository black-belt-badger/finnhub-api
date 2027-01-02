{-# LANGUAGE OverloadedStrings #-}

module Finnhub.CompanyData
  ( Executive (..)
  , CompanyExecutives (..)
  , FilingTone (..)
  , FilingsSentiment (..)
  , FundOwner (..)
  , FundOwnership (..)
  , EmployeeCountPoint (..)
  , EmployeeHistory (..)
  , MarketCapPoint (..)
  , MarketCapHistory (..)
  , InstitutionalManager (..)
  , InstitutionalProfile (..)
  , IsinChange (..)
  , IsinChanges (..)
  , NewsBuzz (..)
  , NewsTone (..)
  , NewsSentiment (..)
  , StockOwner (..)
  , StockOwnership (..)
  , PressRelease (..)
  , PressReleases (..)
  , PriceMetrics (..)
  , RevenueFiling (..)
  , RevenueBreakdown (..)
  , SectorMetric (..)
  , SectorMetrics (..)
  , FilingSimilarity (..)
  , SimilarityIndex (..)
  , StockDividend (..)
  , SymbolChange (..)
  , SymbolChanges (..)
  , companyExecutives
  , filingsSentiment
  , fundOwnership
  , historicalEmployeeCount
  , historicalMarketCap
  , institutionalProfile
  , isinChanges
  , newsSentiment
  , stockOwnership
  , pressReleases
  , priceMetrics
  , revenueBreakdown
  , sectorMetrics
  , similarityIndex
  , stockDividends
  , symbolChanges
  ) where

import Data.Aeson (FromJSON (parseJSON), withObject, (.:?), Object)
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Finnhub (Operation, QueryValue, ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (TypedPayload, typedGet)

data Executive = Executive
  { executiveName :: Maybe Text
  , executiveAge :: Maybe Int64
  , executiveTitle :: Maybe Text
  , executiveSince :: Maybe Text
  , executiveSex :: Maybe Text
  , executiveCompensation :: Maybe Int64
  , executiveCurrency :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON Executive where
  parseJSON = withObject "Executive" $ \fields ->
    Executive <$> fields .:? "name"
    <*> fields .:? "age"
    <*> fields .:? "title"
    <*> fields .:? "since"
    <*> fields .:? "sex"
    <*> fields .:? "compensation"
    <*> fields .:? "currency"

data CompanyExecutives = CompanyExecutives
  { companyExecutivesSymbol :: Maybe Text
  , companyExecutivesExecutive :: Maybe [Executive]
  } deriving (Eq, Show)

instance FromJSON CompanyExecutives where
  parseJSON = withObject "CompanyExecutives" $ \fields ->
    CompanyExecutives <$> fields .:? "symbol"
    <*> fields .:? "executive"

data FilingTone = FilingTone
  { filingToneNegative :: Maybe Scientific
  , filingTonePositive :: Maybe Scientific
  , filingTonePolarity :: Maybe Scientific
  , filingToneLitigious :: Maybe Scientific
  , filingToneUncertainty :: Maybe Scientific
  , filingToneConstraining :: Maybe Scientific
  , filingToneModalWeak :: Maybe Scientific
  , filingToneModalStrong :: Maybe Scientific
  , filingToneModalModerate :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON FilingTone where
  parseJSON = withObject "FilingTone" $ \fields ->
    FilingTone <$> fields .:? "negative"
    <*> fields .:? "positive"
    <*> fields .:? "polarity"
    <*> fields .:? "litigious"
    <*> fields .:? "uncertainty"
    <*> fields .:? "constraining"
    <*> fields .:? "modal-weak"
    <*> fields .:? "modal-strong"
    <*> fields .:? "modal-moderate"

data FilingsSentiment = FilingsSentiment
  { filingsSentimentAccessNumber :: Maybe Text
  , filingsSentimentSymbol :: Maybe Text
  , filingsSentimentCik :: Maybe Text
  , filingsSentimentSentiment :: Maybe FilingTone
  } deriving (Eq, Show)

instance FromJSON FilingsSentiment where
  parseJSON = withObject "FilingsSentiment" $ \fields ->
    FilingsSentiment <$> fields .:? "accessNumber"
    <*> fields .:? "symbol"
    <*> fields .:? "cik"
    <*> fields .:? "sentiment"

data FundOwner = FundOwner
  { fundOwnerName :: Maybe Text
  , fundOwnerShare :: Maybe Int64
  , fundOwnerChange :: Maybe Int64
  , fundOwnerFilingDate :: Maybe Text
  , fundOwnerPortfolioPercent :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON FundOwner where
  parseJSON = withObject "FundOwner" $ \fields ->
    FundOwner <$> fields .:? "name"
    <*> fields .:? "share"
    <*> fields .:? "change"
    <*> fields .:? "filingDate"
    <*> fields .:? "portfolioPercent"

data FundOwnership = FundOwnership
  { fundOwnershipSymbol :: Maybe Text
  , fundOwnershipOwnership :: Maybe [FundOwner]
  } deriving (Eq, Show)

instance FromJSON FundOwnership where
  parseJSON = withObject "FundOwnership" $ \fields ->
    FundOwnership <$> fields .:? "symbol"
    <*> fields .:? "ownership"

data EmployeeCountPoint = EmployeeCountPoint
  { employeeCountPointAtDate :: Maybe Text
  , employeeCountPointEmployee :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON EmployeeCountPoint where
  parseJSON = withObject "EmployeeCountPoint" $ \fields ->
    EmployeeCountPoint <$> fields .:? "atDate"
    <*> fields .:? "employee"

data EmployeeHistory = EmployeeHistory
  { employeeHistorySymbol :: Maybe Text
  , employeeHistoryData :: Maybe [EmployeeCountPoint]
  } deriving (Eq, Show)

instance FromJSON EmployeeHistory where
  parseJSON = withObject "EmployeeHistory" $ \fields ->
    EmployeeHistory <$> fields .:? "symbol"
    <*> fields .:? "data"

data MarketCapPoint = MarketCapPoint
  { marketCapPointAtDate :: Maybe Text
  , marketCapPointMarketCapitalization :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON MarketCapPoint where
  parseJSON = withObject "MarketCapPoint" $ \fields ->
    MarketCapPoint <$> fields .:? "atDate"
    <*> fields .:? "marketCapitalization"

data MarketCapHistory = MarketCapHistory
  { marketCapHistorySymbol :: Maybe Text
  , marketCapHistoryCurrency :: Maybe Text
  , marketCapHistoryData :: Maybe [MarketCapPoint]
  } deriving (Eq, Show)

instance FromJSON MarketCapHistory where
  parseJSON = withObject "MarketCapHistory" $ \fields ->
    MarketCapHistory <$> fields .:? "symbol"
    <*> fields .:? "currency"
    <*> fields .:? "data"

data InstitutionalManager = InstitutionalManager
  { institutionalManagerCik :: Maybe Text
  , institutionalManagerFirmType :: Maybe Text
  , institutionalManagerManager :: Maybe Text
  , institutionalManagerPhilosophy :: Maybe Text
  , institutionalManagerProfile :: Maybe Text
  , institutionalManagerProfileImg :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON InstitutionalManager where
  parseJSON = withObject "InstitutionalManager" $ \fields ->
    InstitutionalManager <$> fields .:? "cik"
    <*> fields .:? "firmType"
    <*> fields .:? "manager"
    <*> fields .:? "philosophy"
    <*> fields .:? "profile"
    <*> fields .:? "profileImg"

data InstitutionalProfile = InstitutionalProfile
  { institutionalProfileCik :: Maybe Text
  , institutionalProfileData :: Maybe [InstitutionalManager]
  } deriving (Eq, Show)

instance FromJSON InstitutionalProfile where
  parseJSON = withObject "InstitutionalProfile" $ \fields ->
    InstitutionalProfile <$> fields .:? "cik"
    <*> fields .:? "data"

data IsinChange = IsinChange
  { isinChangeAtDate :: Maybe Text
  , isinChangeOldIsin :: Maybe Text
  , isinChangeNewIsin :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON IsinChange where
  parseJSON = withObject "IsinChange" $ \fields ->
    IsinChange <$> fields .:? "atDate"
    <*> fields .:? "oldIsin"
    <*> fields .:? "newIsin"

data IsinChanges = IsinChanges
  { isinChangesFromDate :: Maybe Text
  , isinChangesToDate :: Maybe Text
  , isinChangesData :: Maybe [IsinChange]
  } deriving (Eq, Show)

instance FromJSON IsinChanges where
  parseJSON = withObject "IsinChanges" $ \fields ->
    IsinChanges <$> fields .:? "fromDate"
    <*> fields .:? "toDate"
    <*> fields .:? "data"

data NewsBuzz = NewsBuzz
  { newsBuzzArticlesInLastWeek :: Maybe Int64
  , newsBuzzBuzz :: Maybe Scientific
  , newsBuzzWeeklyAverage :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON NewsBuzz where
  parseJSON = withObject "NewsBuzz" $ \fields ->
    NewsBuzz <$> fields .:? "articlesInLastWeek"
    <*> fields .:? "buzz"
    <*> fields .:? "weeklyAverage"

data NewsTone = NewsTone
  { newsToneBearishPercent :: Maybe Scientific
  , newsToneBullishPercent :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON NewsTone where
  parseJSON = withObject "NewsTone" $ \fields ->
    NewsTone <$> fields .:? "bearishPercent"
    <*> fields .:? "bullishPercent"

data NewsSentiment = NewsSentiment
  { newsSentimentSymbol :: Maybe Text
  , newsSentimentBuzz :: Maybe NewsBuzz
  , newsSentimentCompanyNewsScore :: Maybe Scientific
  , newsSentimentSectorAverageBullishPercent :: Maybe Scientific
  , newsSentimentSectorAverageNewsScore :: Maybe Scientific
  , newsSentimentSentiment :: Maybe NewsTone
  } deriving (Eq, Show)

instance FromJSON NewsSentiment where
  parseJSON = withObject "NewsSentiment" $ \fields ->
    NewsSentiment <$> fields .:? "symbol"
    <*> fields .:? "buzz"
    <*> fields .:? "companyNewsScore"
    <*> fields .:? "sectorAverageBullishPercent"
    <*> fields .:? "sectorAverageNewsScore"
    <*> fields .:? "sentiment"

data StockOwner = StockOwner
  { stockOwnerName :: Maybe Text
  , stockOwnerShare :: Maybe Int64
  , stockOwnerChange :: Maybe Int64
  , stockOwnerFilingDate :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON StockOwner where
  parseJSON = withObject "StockOwner" $ \fields ->
    StockOwner <$> fields .:? "name"
    <*> fields .:? "share"
    <*> fields .:? "change"
    <*> fields .:? "filingDate"

data StockOwnership = StockOwnership
  { stockOwnershipSymbol :: Maybe Text
  , stockOwnershipOwnership :: Maybe [StockOwner]
  } deriving (Eq, Show)

instance FromJSON StockOwnership where
  parseJSON = withObject "StockOwnership" $ \fields ->
    StockOwnership <$> fields .:? "symbol"
    <*> fields .:? "ownership"

data PressRelease = PressRelease
  { pressReleaseSymbol :: Maybe Text
  , pressReleaseDatetime :: Maybe Text
  , pressReleaseHeadline :: Maybe Text
  , pressReleaseDescription :: Maybe Text
  , pressReleaseUrl :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON PressRelease where
  parseJSON = withObject "PressRelease" $ \fields ->
    PressRelease <$> fields .:? "symbol"
    <*> fields .:? "datetime"
    <*> fields .:? "headline"
    <*> fields .:? "description"
    <*> fields .:? "url"

data PressReleases = PressReleases
  { pressReleasesSymbol :: Maybe Text
  , pressReleasesMajorDevelopment :: Maybe [PressRelease]
  } deriving (Eq, Show)

instance FromJSON PressReleases where
  parseJSON = withObject "PressReleases" $ \fields ->
    PressReleases <$> fields .:? "symbol"
    <*> fields .:? "majorDevelopment"

data PriceMetrics = PriceMetrics
  { priceMetricsSymbol :: Maybe Text
  , priceMetricsAtDate :: Maybe Text
  , priceMetricsData :: Maybe Object
  } deriving (Eq, Show)

instance FromJSON PriceMetrics where
  parseJSON = withObject "PriceMetrics" $ \fields ->
    PriceMetrics <$> fields .:? "symbol"
    <*> fields .:? "atDate"
    <*> fields .:? "data"

data RevenueFiling = RevenueFiling
  { revenueFilingAccessNumber :: Maybe Text
  , revenueFilingBreakdown :: Maybe Object
  } deriving (Eq, Show)

instance FromJSON RevenueFiling where
  parseJSON = withObject "RevenueFiling" $ \fields ->
    RevenueFiling <$> fields .:? "accessNumber"
    <*> fields .:? "breakdown"

data RevenueBreakdown = RevenueBreakdown
  { revenueBreakdownSymbol :: Maybe Text
  , revenueBreakdownCik :: Maybe Text
  , revenueBreakdownData :: Maybe [RevenueFiling]
  } deriving (Eq, Show)

instance FromJSON RevenueBreakdown where
  parseJSON = withObject "RevenueBreakdown" $ \fields ->
    RevenueBreakdown <$> fields .:? "symbol"
    <*> fields .:? "cik"
    <*> fields .:? "data"

data SectorMetric = SectorMetric
  { sectorMetricSector :: Maybe Text
  , sectorMetricMetrics :: Maybe Object
  } deriving (Eq, Show)

instance FromJSON SectorMetric where
  parseJSON = withObject "SectorMetric" $ \fields ->
    SectorMetric <$> fields .:? "sector"
    <*> fields .:? "metrics"

data SectorMetrics = SectorMetrics
  { sectorMetricsRegion :: Maybe Text
  , sectorMetricsData :: Maybe [SectorMetric]
  } deriving (Eq, Show)

instance FromJSON SectorMetrics where
  parseJSON = withObject "SectorMetrics" $ \fields ->
    SectorMetrics <$> fields .:? "region"
    <*> fields .:? "data"

data FilingSimilarity = FilingSimilarity
  { filingSimilarityCik :: Maybe Text
  , filingSimilarityItem1 :: Maybe Scientific
  , filingSimilarityItem1a :: Maybe Scientific
  , filingSimilarityItem2 :: Maybe Scientific
  , filingSimilarityItem7 :: Maybe Scientific
  , filingSimilarityItem7a :: Maybe Scientific
  , filingSimilarityAccessNumber :: Maybe Text
  , filingSimilarityForm :: Maybe Text
  , filingSimilarityFiledDate :: Maybe Text
  , filingSimilarityAcceptedDate :: Maybe Text
  , filingSimilarityReportUrl :: Maybe Text
  , filingSimilarityFilingUrl :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON FilingSimilarity where
  parseJSON = withObject "FilingSimilarity" $ \fields ->
    FilingSimilarity <$> fields .:? "cik"
    <*> fields .:? "item1"
    <*> fields .:? "item1a"
    <*> fields .:? "item2"
    <*> fields .:? "item7"
    <*> fields .:? "item7a"
    <*> fields .:? "accessNumber"
    <*> fields .:? "form"
    <*> fields .:? "filedDate"
    <*> fields .:? "acceptedDate"
    <*> fields .:? "reportUrl"
    <*> fields .:? "filingUrl"

data SimilarityIndex = SimilarityIndex
  { similarityIndexSymbol :: Maybe Text
  , similarityIndexCik :: Maybe Text
  , similarityIndexSimilarity :: Maybe [FilingSimilarity]
  } deriving (Eq, Show)

instance FromJSON SimilarityIndex where
  parseJSON = withObject "SimilarityIndex" $ \fields ->
    SimilarityIndex <$> fields .:? "symbol"
    <*> fields .:? "cik"
    <*> fields .:? "similarity"

data StockDividend = StockDividend
  { stockDividendSymbol :: Maybe Text
  , stockDividendDate :: Maybe Text
  , stockDividendAmount :: Maybe Scientific
  , stockDividendAdjustedAmount :: Maybe Scientific
  , stockDividendPayDate :: Maybe Text
  , stockDividendRecordDate :: Maybe Text
  , stockDividendDeclarationDate :: Maybe Text
  , stockDividendCurrency :: Maybe Text
  , stockDividendFreq :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON StockDividend where
  parseJSON = withObject "StockDividend" $ \fields ->
    StockDividend <$> fields .:? "symbol"
    <*> fields .:? "date"
    <*> fields .:? "amount"
    <*> fields .:? "adjustedAmount"
    <*> fields .:? "payDate"
    <*> fields .:? "recordDate"
    <*> fields .:? "declarationDate"
    <*> fields .:? "currency"
    <*> fields .:? "freq"

data SymbolChange = SymbolChange
  { symbolChangeAtDate :: Maybe Text
  , symbolChangeOldSymbol :: Maybe Text
  , symbolChangeNewSymbol :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON SymbolChange where
  parseJSON = withObject "SymbolChange" $ \fields ->
    SymbolChange <$> fields .:? "atDate"
    <*> fields .:? "oldSymbol"
    <*> fields .:? "newSymbol"

data SymbolChanges = SymbolChanges
  { symbolChangesFromDate :: Maybe Text
  , symbolChangesToDate :: Maybe Text
  , symbolChangesData :: Maybe [SymbolChange]
  } deriving (Eq, Show)

instance FromJSON SymbolChanges where
  parseJSON = withObject "SymbolChanges" $ \fields ->
    SymbolChanges <$> fields .:? "fromDate"
    <*> fields .:? "toDate"
    <*> fields .:? "data"

companyExecutives :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload CompanyExecutives))
companyExecutives args = typedGet F.CompanyExecutive args parseJSON

filingsSentiment :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload FilingsSentiment))
filingsSentiment args = typedGet F.FilingsSentiment args parseJSON

fundOwnership :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload FundOwnership))
fundOwnership args = typedGet F.FundOwnership args parseJSON

historicalEmployeeCount :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EmployeeHistory))
historicalEmployeeCount args = typedGet F.HistoricalEmployeeCount args parseJSON

historicalMarketCap :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload MarketCapHistory))
historicalMarketCap args = typedGet F.HistoricalMarketCap args parseJSON

institutionalProfile :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload InstitutionalProfile))
institutionalProfile args = typedGet F.InstitutionalProfile args parseJSON

isinChanges :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload IsinChanges))
isinChanges args = typedGet F.IsinChange args parseJSON

newsSentiment :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload NewsSentiment))
newsSentiment args = typedGet F.NewsSentiment args parseJSON

stockOwnership :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload StockOwnership))
stockOwnership args = typedGet F.Ownership args parseJSON

pressReleases :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload PressReleases))
pressReleases args = typedGet F.PressReleases args parseJSON

priceMetrics :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload PriceMetrics))
priceMetrics args = typedGet F.PriceMetrics args parseJSON

revenueBreakdown :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload RevenueBreakdown))
revenueBreakdown args = typedGet F.RevenueBreakdown args parseJSON

sectorMetrics :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload SectorMetrics))
sectorMetrics args = typedGet F.SectorMetric args parseJSON

similarityIndex :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload SimilarityIndex))
similarityIndex args = typedGet F.SimilarityIndex args parseJSON

stockDividends :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload [StockDividend]))
stockDividends args = typedGet F.StockDividends args parseJSON

symbolChanges :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload SymbolChanges))
symbolChanges args = typedGet F.SymbolChange args parseJSON
