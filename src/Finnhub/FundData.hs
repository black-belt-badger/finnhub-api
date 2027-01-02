{-# LANGUAGE OverloadedStrings #-}

module Finnhub.FundData
  ( EconomicRelease (..)
  , EconomicCalendarResults (..)
  , SizeAllocation (..)
  , EtfAllocation (..)
  , CountryWeight (..)
  , EtfCountryExposure (..)
  , EtfDetails (..)
  , EtfProfile (..)
  , IndustryWeight (..)
  , EtfSectorExposure (..)
  , ConstituentWeight (..)
  , IndexConstituents (..)
  , MutualFundCountryExposure (..)
  , FundDisclosure (..)
  , MutualFundDetails (..)
  , MutualFundProfile (..)
  , SectorWeight (..)
  , MutualFundSectorExposure (..)
  , economicCalendar
  , etfAllocation
  , etfCountryExposure
  , etfProfile
  , etfSectorExposure
  , indexConstituents
  , mutualFundCountryExposure
  , mutualFundEet
  , mutualFundEetPai
  , mutualFundProfile
  , mutualFundSectorExposure
  ) where

import Data.Aeson (FromJSON (parseJSON), withObject, (.:?), Object)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Finnhub (Operation, QueryValue, ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (TypedPayload, typedGet)

data EconomicRelease = EconomicRelease
  { economicReleaseActual :: Maybe Scientific
  , economicReleasePrev :: Maybe Scientific
  , economicReleaseCountry :: Maybe Text
  , economicReleaseUnit :: Maybe Text
  , economicReleaseEstimate :: Maybe Scientific
  , economicReleaseEvent :: Maybe Text
  , economicReleaseImpact :: Maybe Text
  , economicReleaseTime :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON EconomicRelease where
  parseJSON = withObject "EconomicRelease" $ \fields ->
    EconomicRelease <$> fields .:? "actual"
    <*> fields .:? "prev"
    <*> fields .:? "country"
    <*> fields .:? "unit"
    <*> fields .:? "estimate"
    <*> fields .:? "event"
    <*> fields .:? "impact"
    <*> fields .:? "time"

data EconomicCalendarResults = EconomicCalendarResults
  { economicCalendarResultsEconomicCalendar :: Maybe [EconomicRelease]
  } deriving (Eq, Show)

instance FromJSON EconomicCalendarResults where
  parseJSON = withObject "EconomicCalendarResults" $ \fields ->
    EconomicCalendarResults <$> fields .:? "economicCalendar"

data SizeAllocation = SizeAllocation
  { sizeAllocationLargeBlend :: Maybe Scientific
  , sizeAllocationLargeGrowth :: Maybe Scientific
  , sizeAllocationLargeValue :: Maybe Scientific
  , sizeAllocationMidBlend :: Maybe Scientific
  , sizeAllocationMidGrowth :: Maybe Scientific
  , sizeAllocationMidValue :: Maybe Scientific
  , sizeAllocationSmallBlend :: Maybe Scientific
  , sizeAllocationSmallGrowth :: Maybe Scientific
  , sizeAllocationSmallValue :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON SizeAllocation where
  parseJSON = withObject "SizeAllocation" $ \fields ->
    SizeAllocation <$> fields .:? "largeBlend"
    <*> fields .:? "largeGrowth"
    <*> fields .:? "largeValue"
    <*> fields .:? "midBlend"
    <*> fields .:? "midGrowth"
    <*> fields .:? "midValue"
    <*> fields .:? "smallBlend"
    <*> fields .:? "smallGrowth"
    <*> fields .:? "smallValue"

data EtfAllocation = EtfAllocation
  { etfAllocationSymbol :: Maybe Text
  , etfAllocationData :: Maybe SizeAllocation
  } deriving (Eq, Show)

instance FromJSON EtfAllocation where
  parseJSON = withObject "EtfAllocation" $ \fields ->
    EtfAllocation <$> fields .:? "symbol"
    <*> fields .:? "data"

data CountryWeight = CountryWeight
  { countryWeightCountry :: Maybe Text
  , countryWeightExposure :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON CountryWeight where
  parseJSON = withObject "CountryWeight" $ \fields ->
    CountryWeight <$> fields .:? "country"
    <*> fields .:? "exposure"

data EtfCountryExposure = EtfCountryExposure
  { etfCountryExposureSymbol :: Maybe Text
  , etfCountryExposureCountryExposure :: Maybe [CountryWeight]
  } deriving (Eq, Show)

instance FromJSON EtfCountryExposure where
  parseJSON = withObject "EtfCountryExposure" $ \fields ->
    EtfCountryExposure <$> fields .:? "symbol"
    <*> fields .:? "countryExposure"

data EtfDetails = EtfDetails
  { etfDetailsName :: Maybe Text
  , etfDetailsAssetClass :: Maybe Text
  , etfDetailsInvestmentSegment :: Maybe Text
  , etfDetailsAum :: Maybe Scientific
  , etfDetailsNav :: Maybe Scientific
  , etfDetailsNavCurrency :: Maybe Text
  , etfDetailsExpenseRatio :: Maybe Scientific
  , etfDetailsTrackingIndex :: Maybe Text
  , etfDetailsEtfCompany :: Maybe Text
  , etfDetailsDomicile :: Maybe Text
  , etfDetailsInceptionDate :: Maybe Text
  , etfDetailsWebsite :: Maybe Text
  , etfDetailsLogo :: Maybe Text
  , etfDetailsIsin :: Maybe Text
  , etfDetailsCusip :: Maybe Text
  , etfDetailsPriceToEarnings :: Maybe Scientific
  , etfDetailsPriceToBook :: Maybe Scientific
  , etfDetailsAvgVolume :: Maybe Scientific
  , etfDetailsDescription :: Maybe Text
  , etfDetailsIsInverse :: Maybe Bool
  , etfDetailsIsLeveraged :: Maybe Bool
  , etfDetailsLeverageFactor :: Maybe Scientific
  , etfDetailsDividendYield :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON EtfDetails where
  parseJSON = withObject "EtfDetails" $ \fields ->
    EtfDetails <$> fields .:? "name"
    <*> fields .:? "assetClass"
    <*> fields .:? "investmentSegment"
    <*> fields .:? "aum"
    <*> fields .:? "nav"
    <*> fields .:? "navCurrency"
    <*> fields .:? "expenseRatio"
    <*> fields .:? "trackingIndex"
    <*> fields .:? "etfCompany"
    <*> fields .:? "domicile"
    <*> fields .:? "inceptionDate"
    <*> fields .:? "website"
    <*> fields .:? "logo"
    <*> fields .:? "isin"
    <*> fields .:? "cusip"
    <*> fields .:? "priceToEarnings"
    <*> fields .:? "priceToBook"
    <*> fields .:? "avgVolume"
    <*> fields .:? "description"
    <*> fields .:? "isInverse"
    <*> fields .:? "isLeveraged"
    <*> fields .:? "leverageFactor"
    <*> fields .:? "dividendYield"

data EtfProfile = EtfProfile
  { etfProfileSymbol :: Maybe Text
  , etfProfileProfile :: Maybe EtfDetails
  } deriving (Eq, Show)

instance FromJSON EtfProfile where
  parseJSON = withObject "EtfProfile" $ \fields ->
    EtfProfile <$> fields .:? "symbol"
    <*> fields .:? "profile"

data IndustryWeight = IndustryWeight
  { industryWeightIndustry :: Maybe Text
  , industryWeightExposure :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON IndustryWeight where
  parseJSON = withObject "IndustryWeight" $ \fields ->
    IndustryWeight <$> fields .:? "industry"
    <*> fields .:? "exposure"

data EtfSectorExposure = EtfSectorExposure
  { etfSectorExposureSymbol :: Maybe Text
  , etfSectorExposureSectorExposure :: Maybe [IndustryWeight]
  } deriving (Eq, Show)

instance FromJSON EtfSectorExposure where
  parseJSON = withObject "EtfSectorExposure" $ \fields ->
    EtfSectorExposure <$> fields .:? "symbol"
    <*> fields .:? "sectorExposure"

data ConstituentWeight = ConstituentWeight
  { constituentWeightSymbol :: Maybe Text
  , constituentWeightName :: Maybe Text
  , constituentWeightIsin :: Maybe Text
  , constituentWeightCusip :: Maybe Text
  , constituentWeightShareClassFIGI :: Maybe Text
  , constituentWeightWeight :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON ConstituentWeight where
  parseJSON = withObject "ConstituentWeight" $ \fields ->
    ConstituentWeight <$> fields .:? "symbol"
    <*> fields .:? "name"
    <*> fields .:? "isin"
    <*> fields .:? "cusip"
    <*> fields .:? "shareClassFIGI"
    <*> fields .:? "weight"

data IndexConstituents = IndexConstituents
  { indexConstituentsSymbol :: Maybe Text
  , indexConstituentsConstituents :: Maybe [Text]
  , indexConstituentsConstituentsBreakdown :: Maybe [ConstituentWeight]
  } deriving (Eq, Show)

instance FromJSON IndexConstituents where
  parseJSON = withObject "IndexConstituents" $ \fields ->
    IndexConstituents <$> fields .:? "symbol"
    <*> fields .:? "constituents"
    <*> fields .:? "constituentsBreakdown"

data MutualFundCountryExposure = MutualFundCountryExposure
  { mutualFundCountryExposureSymbol :: Maybe Text
  , mutualFundCountryExposureCountryExposure :: Maybe [CountryWeight]
  } deriving (Eq, Show)

instance FromJSON MutualFundCountryExposure where
  parseJSON = withObject "MutualFundCountryExposure" $ \fields ->
    MutualFundCountryExposure <$> fields .:? "symbol"
    <*> fields .:? "countryExposure"

data FundDisclosure = FundDisclosure
  { fundDisclosureIsin :: Maybe Text
  , fundDisclosureData :: Maybe Object
  } deriving (Eq, Show)

instance FromJSON FundDisclosure where
  parseJSON = withObject "FundDisclosure" $ \fields ->
    FundDisclosure <$> fields .:? "isin"
    <*> fields .:? "data"

data MutualFundDetails = MutualFundDetails
  { mutualFundDetailsName :: Maybe Text
  , mutualFundDetailsCategory :: Maybe Text
  , mutualFundDetailsInvestmentSegment :: Maybe Text
  , mutualFundDetailsTotalNav :: Maybe Scientific
  , mutualFundDetailsExpenseRatio :: Maybe Scientific
  , mutualFundDetailsBenchmark :: Maybe Text
  , mutualFundDetailsInceptionDate :: Maybe Text
  , mutualFundDetailsDescription :: Maybe Text
  , mutualFundDetailsFundFamily :: Maybe Text
  , mutualFundDetailsFundCompany :: Maybe Text
  , mutualFundDetailsManager :: Maybe Text
  , mutualFundDetailsStatus :: Maybe Text
  , mutualFundDetailsBeta :: Maybe Scientific
  , mutualFundDetailsDeferredLoad :: Maybe Scientific
  , mutualFundDetailsFee12b1 :: Maybe Scientific
  , mutualFundDetailsFrontLoad :: Maybe Scientific
  , mutualFundDetailsIraMinInvestment :: Maybe Scientific
  , mutualFundDetailsIsin :: Maybe Text
  , mutualFundDetailsCusip :: Maybe Text
  , mutualFundDetailsMaxRedemptionFee :: Maybe Scientific
  , mutualFundDetailsStandardMinInvestment :: Maybe Scientific
  , mutualFundDetailsTurnover :: Maybe Scientific
  , mutualFundDetailsSeriesId :: Maybe Text
  , mutualFundDetailsSeriesName :: Maybe Text
  , mutualFundDetailsClassId :: Maybe Text
  , mutualFundDetailsClassName :: Maybe Text
  , mutualFundDetailsSfdrClassification :: Maybe Text
  , mutualFundDetailsCurrency :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON MutualFundDetails where
  parseJSON = withObject "MutualFundDetails" $ \fields ->
    MutualFundDetails <$> fields .:? "name"
    <*> fields .:? "category"
    <*> fields .:? "investmentSegment"
    <*> fields .:? "totalNav"
    <*> fields .:? "expenseRatio"
    <*> fields .:? "benchmark"
    <*> fields .:? "inceptionDate"
    <*> fields .:? "description"
    <*> fields .:? "fundFamily"
    <*> fields .:? "fundCompany"
    <*> fields .:? "manager"
    <*> fields .:? "status"
    <*> fields .:? "beta"
    <*> fields .:? "deferredLoad"
    <*> fields .:? "fee12b1"
    <*> fields .:? "frontLoad"
    <*> fields .:? "iraMinInvestment"
    <*> fields .:? "isin"
    <*> fields .:? "cusip"
    <*> fields .:? "maxRedemptionFee"
    <*> fields .:? "standardMinInvestment"
    <*> fields .:? "turnover"
    <*> fields .:? "seriesId"
    <*> fields .:? "seriesName"
    <*> fields .:? "classId"
    <*> fields .:? "className"
    <*> fields .:? "sfdrClassification"
    <*> fields .:? "currency"

data MutualFundProfile = MutualFundProfile
  { mutualFundProfileSymbol :: Maybe Text
  , mutualFundProfileProfile :: Maybe MutualFundDetails
  } deriving (Eq, Show)

instance FromJSON MutualFundProfile where
  parseJSON = withObject "MutualFundProfile" $ \fields ->
    MutualFundProfile <$> fields .:? "symbol"
    <*> fields .:? "profile"

data SectorWeight = SectorWeight
  { sectorWeightSector :: Maybe Text
  , sectorWeightExposure :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON SectorWeight where
  parseJSON = withObject "SectorWeight" $ \fields ->
    SectorWeight <$> fields .:? "sector"
    <*> fields .:? "exposure"

data MutualFundSectorExposure = MutualFundSectorExposure
  { mutualFundSectorExposureSymbol :: Maybe Text
  , mutualFundSectorExposureSectorExposure :: Maybe [SectorWeight]
  } deriving (Eq, Show)

instance FromJSON MutualFundSectorExposure where
  parseJSON = withObject "MutualFundSectorExposure" $ \fields ->
    MutualFundSectorExposure <$> fields .:? "symbol"
    <*> fields .:? "sectorExposure"

economicCalendar :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EconomicCalendarResults))
economicCalendar args = typedGet F.EconomicCalendar args parseJSON

etfAllocation :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EtfAllocation))
etfAllocation args = typedGet F.EtfsAllocation args parseJSON

etfCountryExposure :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EtfCountryExposure))
etfCountryExposure args = typedGet F.EtfsCountryExposure args parseJSON

etfProfile :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EtfProfile))
etfProfile args = typedGet F.EtfsProfile args parseJSON

etfSectorExposure :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EtfSectorExposure))
etfSectorExposure args = typedGet F.EtfsSectorExposure args parseJSON

indexConstituents :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload IndexConstituents))
indexConstituents args = typedGet F.IndicesConstituents args parseJSON

mutualFundCountryExposure :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload MutualFundCountryExposure))
mutualFundCountryExposure args = typedGet F.MutualFundCountryExposure args parseJSON

mutualFundEet :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload FundDisclosure))
mutualFundEet args = typedGet F.MutualFundEet args parseJSON

mutualFundEetPai :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload FundDisclosure))
mutualFundEetPai args = typedGet F.MutualFundEetPai args parseJSON

mutualFundProfile :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload MutualFundProfile))
mutualFundProfile args = typedGet F.MutualFundProfile args parseJSON

mutualFundSectorExposure :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload MutualFundSectorExposure))
mutualFundSectorExposure args = typedGet F.MutualFundSectorExposure args parseJSON
