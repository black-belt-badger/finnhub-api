{-# LANGUAGE OverloadedStrings #-}

-- | FDA events, lobbying, federal awards, patents and visa applications.
module Finnhub.AlternativeData
  ( FdaMeeting (..), fdaMeetings
  , LobbyingDisclosure (..), stockLobbying
  , FederalAward (..), stockUsaSpending
  , SpendingArchive (..), spendingArchive, spendingArchiveContract
  , Patent (..), stockPatents
  , VisaApplication (..), stockVisas
  ) where

import Data.Aeson (FromJSON (parseJSON), withObject, (.:?))
import Data.ByteString (ByteString)
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Finnhub (Operation, ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Operation (opaqueOperation)
import Finnhub.Internal.Typed (DateRange, SymbolRows, TypedPayload, dateArgs, textArg, typedGet)

fdaMeetings :: Either ValidationError (Operation (TypedPayload [FdaMeeting]))
fdaMeetings = typedGet F.FdaCommitteeMeetingCalendar [] parseJSON

stockLobbying :: Text -> DateRange -> Either ValidationError (Operation (TypedPayload (SymbolRows LobbyingDisclosure)))
stockLobbying ticker range = typedGet F.StockLobbying (textArg "symbol" ticker : dateArgs range) parseJSON

-- | Award details and links are data. A caller chooses whether to retrieve a
-- linked document or archive.
stockUsaSpending :: Text -> DateRange -> Either ValidationError (Operation (TypedPayload (SymbolRows FederalAward)))
stockUsaSpending ticker range = typedGet F.StockUsaSpending (textArg "symbol" ticker : dateArgs range) parseJSON

-- | Archive selectors linked by the provider guide. The archive is a
-- different mode from the ordinary symbol/date query on the same path.
data SpendingArchive = Before2021 | Archive2021 | Archive2022 | Archive2023 | Archive2024
  deriving (Bounded, Enum, Eq, Show)

spendingArchive :: SpendingArchive -> Operation ByteString
spendingArchive archive = opaqueOperation spendingArchiveContract [("fileId", selector)]
  where
    selector = case archive of
      Before2021 -> "before_2021"
      Archive2021 -> "2021"
      Archive2022 -> "2022"
      Archive2023 -> "2023"
      Archive2024 -> "2024"

spendingArchiveContract :: F.Contract
spendingArchiveContract = (F.restContract F.StockUsaSpending)
  { F.operationId = "stock-usa-spending-archive"
  , F.responseKind = F.Opaque
  , F.lifecycle = F.OutsideMenu
  , F.access = F.AccessUnconfirmed
  , F.accessAsOf = "2027-01-02"
  , F.offlineEvidence = "Synthetic loopback fixture"
  }

stockPatents :: Text -> DateRange -> Either ValidationError (Operation (TypedPayload (SymbolRows Patent)))
stockPatents ticker range = typedGet F.StockUsptoPatent (textArg "symbol" ticker : dateArgs range) parseJSON

stockVisas :: Text -> DateRange -> Either ValidationError (Operation (TypedPayload (SymbolRows VisaApplication)))
stockVisas ticker range = typedGet F.StockVisaApplication (textArg "symbol" ticker : dateArgs range) parseJSON

data FdaMeeting = FdaMeeting
  { meetingFromDate :: Maybe Text
  , meetingToDate :: Maybe Text
  , meetingDescription :: Maybe Text
  , meetingUrl :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON FdaMeeting where
  parseJSON = withObject "FdaMeeting" $ \row -> FdaMeeting
    <$> row .:? "fromDate" <*> row .:? "toDate" <*> row .:? "eventDescription"
    <*> row .:? "url"

data LobbyingDisclosure = LobbyingDisclosure
  { lobbyingSymbol :: Maybe Text
  , lobbyingName :: Maybe Text
  , lobbyingDescription :: Maybe Text
  , lobbyingCountry :: Maybe Text
  , lobbyingYear :: Maybe Int64
  , lobbyingPeriod :: Maybe Text
  , lobbyingIncome :: Maybe Scientific
  , lobbyingExpenses :: Maybe Scientific
  , lobbyingDocumentUrl :: Maybe Text
  , lobbyingPostedName :: Maybe Text
  , lobbyingDate :: Maybe Text
  , lobbyingClientId :: Maybe Text
  , lobbyingRegistrantId :: Maybe Text
  , lobbyingSenateId :: Maybe Text
  , lobbyingHouseRegistrantId :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON LobbyingDisclosure where
  parseJSON = withObject "LobbyingDisclosure" $ \row -> LobbyingDisclosure
    <$> row .:? "symbol" <*> row .:? "name" <*> row .:? "description"
    <*> row .:? "country" <*> row .:? "year" <*> row .:? "period"
    <*> row .:? "income" <*> row .:? "expenses" <*> row .:? "documentUrl"
    <*> row .:? "postedName" <*> row .:? "date" <*> row .:? "clientId"
    <*> row .:? "registrantId" <*> row .:? "senateId" <*> row .:? "houseregistrantId"

data FederalAward = FederalAward
  { awardSymbol :: Maybe Text
  , awardRecipientName :: Maybe Text
  , awardRecipientParentName :: Maybe Text
  , awardDescription :: Maybe Text
  , awardCountry :: Maybe Text
  , awardActionDate :: Maybe Text
  , awardTotalValue :: Maybe Scientific
  , awardPerformanceStartDate :: Maybe Text
  , awardPerformanceEndDate :: Maybe Text
  , awardAwardingAgencyName :: Maybe Text
  , awardAwardingSubAgencyName :: Maybe Text
  , awardAwardingOfficeName :: Maybe Text
  , awardPerformanceCountry :: Maybe Text
  , awardPerformanceCity :: Maybe Text
  , awardPerformanceCounty :: Maybe Text
  , awardPerformanceState :: Maybe Text
  , awardPerformanceZipCode :: Maybe Text
  , awardPerformanceCongressionalDistrict :: Maybe Text
  , awardNaicsCode :: Maybe Text
  , awardPermalink :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON FederalAward where
  parseJSON = withObject "FederalAward" $ \row -> FederalAward
    <$> row .:? "symbol" <*> row .:? "recipientName" <*> row .:? "recipientParentName"
    <*> row .:? "awardDescription" <*> row .:? "country" <*> row .:? "actionDate"
    <*> row .:? "totalValue" <*> row .:? "performanceStartDate" <*> row .:? "performanceEndDate"
    <*> row .:? "awardingAgencyName" <*> row .:? "awardingSubAgencyName" <*> row .:? "awardingOfficeName"
    <*> row .:? "performanceCountry" <*> row .:? "performanceCity" <*> row .:? "performanceCounty"
    <*> row .:? "performanceState" <*> row .:? "performanceZipCode" <*> row .:? "performanceCongressionalDistrict"
    <*> row .:? "naicsCode" <*> row .:? "permalink"

data Patent = Patent
  { patentApplicationNumber :: Maybe Text
  , patentFilingCompanies :: Maybe [Text]
  , patentFilingDate :: Maybe Text
  , patentDescription :: Maybe Text
  , patentFilingStatus :: Maybe Text
  , patentNumber :: Maybe Text
  , patentPublicationDate :: Maybe Text
  , patentType :: Maybe Text
  , patentUrl :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON Patent where
  parseJSON = withObject "Patent" $ \row -> Patent
    <$> row .:? "applicationNumber" <*> row .:? "companyFilingName" <*> row .:? "filingDate"
    <*> row .:? "description" <*> row .:? "filingStatus" <*> row .:? "patentNumber"
    <*> row .:? "publicationDate" <*> row .:? "patentType" <*> row .:? "url"

data VisaApplication = VisaApplication
  { visaYear :: Maybe Int64
  , visaQuarter :: Maybe Int64
  , visaSymbol :: Maybe Text
  , visaCaseNumber :: Maybe Text
  , visaCaseStatus :: Maybe Text
  , visaReceivedDate :: Maybe Text
  , visaClass :: Maybe Text
  , visaJobTitle :: Maybe Text
  , visaSocCode :: Maybe Text
  , visaFullTimePosition :: Maybe Text
  , visaBeginDate :: Maybe Text
  , visaEndDate :: Maybe Text
  , visaEmployerName :: Maybe Text
  , visaWorksiteAddress :: Maybe Text
  , visaWorksiteCity :: Maybe Text
  , visaWorksiteCounty :: Maybe Text
  , visaWorksiteState :: Maybe Text
  , visaWorksitePostalCode :: Maybe Text
  , visaWageRangeFrom :: Maybe Scientific
  , visaWageRangeTo :: Maybe Scientific
  , visaWageUnitOfPay :: Maybe Text
  , visaWageLevel :: Maybe Text
  , visaH1BDependent :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON VisaApplication where
  parseJSON = withObject "VisaApplication" $ \row -> VisaApplication
    <$> row .:? "year" <*> row .:? "quarter" <*> row .:? "symbol"
    <*> row .:? "caseNumber" <*> row .:? "caseStatus" <*> row .:? "receivedDate"
    <*> row .:? "visaClass" <*> row .:? "jobTitle" <*> row .:? "socCode"
    <*> row .:? "fullTimePosition" <*> row .:? "beginDate" <*> row .:? "endDate"
    <*> row .:? "employerName" <*> row .:? "worksiteAddress" <*> row .:? "worksiteCity"
    <*> row .:? "worksiteCounty" <*> row .:? "worksiteState" <*> row .:? "worksitePostalCode"
    <*> row .:? "wageRangeFrom" <*> row .:? "wageRangeTo" <*> row .:? "wageUnitOfPay"
    <*> row .:? "wageLevel" <*> row .:? "h1bDependent"
