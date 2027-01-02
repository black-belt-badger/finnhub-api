{-# LANGUAGE OverloadedStrings #-}

module Finnhub.EnterpriseData
  ( ChatResponse (..)
  , ChatFragment (..)
  , AirlinePricePoint (..)
  , AirlinePriceIndex (..)
  , BankBranch (..)
  , BankBranches (..)
  , EarningsQualityPoint (..)
  , EarningsQuality (..)
  , EsgScore (..)
  , EsgHistoryPoint (..)
  , EsgHistory (..)
  , CongressionalTrade (..)
  , CongressionalTrading (..)
  , CovidObservation (..)
  , EarningsCall (..)
  , EarningsCallCalendar (..)
  , ThemeMember (..)
  , InvestmentTheme (..)
  , NewsroomEntry (..)
  , Newsroom (..)
  , RevenueBreakdownKpi (..)
  , SocialSentimentPoint (..)
  , SocialSentiment (..)
  , PresentationMetadata (..)
  , StockPresentations (..)
  , SupplyRelationship (..)
  , SupplyChain (..)
  , TranscriptSegment (..)
  , CallParticipant (..)
  , CallTranscript (..)
  , TranscriptMetadata (..)
  , TranscriptList (..)
  , FilingFilterOption (..)
  , InternationalFiling (..)
  , FilingDocument (..)
  , FilingExcerptSearch (..)
  , chatResponse
  , airlinePriceIndex
  , bankBranches
  , earningsQuality
  , esgScore
  , historicalEsgScores
  , congressionalTrading
  , covidUs
  , earningsCallLive
  , investmentThemes
  , newsroom
  , revenueBreakdownKpi
  , socialSentiment
  , stockPresentations
  , supplyChain
  , callTranscript
  , transcriptList
  , filingFilterOptions
  , internationalFilings
  , filingExcerptSearch
  ) where

import Data.Aeson (FromJSON (parseJSON), withObject, (.:?), Object, Value (..))
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Finnhub (Operation, QueryValue, ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (TypedPayload, typedGet, typedOperation)

-- | These arrays can contain both human-readable text and structured data.
data ChatFragment = ChatText Text | ChatObject Object
  deriving (Eq, Show)

instance FromJSON ChatFragment where
  parseJSON (String value) = pure (ChatText value)
  parseJSON (Object value) = pure (ChatObject value)
  parseJSON _ = fail "Expected a chat string or object"

data ChatResponse = ChatResponse
  { chatResponseChatId :: Maybe Text
  , chatResponseContent :: Maybe Text
  , chatResponseQuerySummary :: Maybe Text
  , chatResponseRelatedQueries :: Maybe [ChatFragment]
  , chatResponseTickers :: Maybe [Object]
  , chatResponseSources :: Maybe [Object]
  , chatResponseWidgets :: Maybe [ChatFragment]
  } deriving (Eq, Show)

instance FromJSON ChatResponse where
  parseJSON = withObject "ChatResponse" $ \fields ->
    ChatResponse <$> fields .:? "chatId"
    <*> fields .:? "content"
    <*> fields .:? "querySummary"
    <*> fields .:? "relatedQueries"
    <*> fields .:? "tickers"
    <*> fields .:? "sources"
    <*> fields .:? "widgets"

data AirlinePricePoint = AirlinePricePoint
  { airlinePricePointDate :: Maybe Text
  , airlinePricePointPriceIndex :: Maybe Scientific
  , airlinePricePointDailyAvgPrice :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON AirlinePricePoint where
  parseJSON = withObject "AirlinePricePoint" $ \fields ->
    AirlinePricePoint <$> fields .:? "date"
    <*> fields .:? "priceIndex"
    <*> fields .:? "dailyAvgPrice"

data AirlinePriceIndex = AirlinePriceIndex
  { airlinePriceIndexAirline :: Maybe Text
  , airlinePriceIndexFrom :: Maybe Text
  , airlinePriceIndexTo :: Maybe Text
  , airlinePriceIndexData :: Maybe [AirlinePricePoint]
  } deriving (Eq, Show)

instance FromJSON AirlinePriceIndex where
  parseJSON = withObject "AirlinePriceIndex" $ \fields ->
    AirlinePriceIndex <$> fields .:? "airline"
    <*> fields .:? "from"
    <*> fields .:? "to"
    <*> fields .:? "data"

data BankBranch = BankBranch
  { bankBranchBranchId :: Maybe Text
  , bankBranchAddress :: Maybe Text
  , bankBranchState :: Maybe Text
  , bankBranchZipCode :: Maybe Text
  , bankBranchDate :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON BankBranch where
  parseJSON = withObject "BankBranch" $ \fields ->
    BankBranch <$> fields .:? "branchId"
    <*> fields .:? "address"
    <*> fields .:? "state"
    <*> fields .:? "zipCode"
    <*> fields .:? "date"

data BankBranches = BankBranches
  { bankBranchesSymbol :: Maybe Text
  , bankBranchesData :: Maybe [BankBranch]
  } deriving (Eq, Show)

instance FromJSON BankBranches where
  parseJSON = withObject "BankBranches" $ \fields ->
    BankBranches <$> fields .:? "symbol"
    <*> fields .:? "data"

data EarningsQualityPoint = EarningsQualityPoint
  { earningsQualityPointPeriod :: Maybe Text
  , earningsQualityPointGrowth :: Maybe Scientific
  , earningsQualityPointProfitability :: Maybe Scientific
  , earningsQualityPointCashGenerationCapitalAllocation :: Maybe Scientific
  , earningsQualityPointLeverage :: Maybe Scientific
  , earningsQualityPointScore :: Maybe Scientific
  , earningsQualityPointLetterScore :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON EarningsQualityPoint where
  parseJSON = withObject "EarningsQualityPoint" $ \fields ->
    EarningsQualityPoint <$> fields .:? "period"
    <*> fields .:? "growth"
    <*> fields .:? "profitability"
    <*> fields .:? "cashGenerationCapitalAllocation"
    <*> fields .:? "leverage"
    <*> fields .:? "score"
    <*> fields .:? "letterScore"

data EarningsQuality = EarningsQuality
  { earningsQualitySymbol :: Maybe Text
  , earningsQualityFreq :: Maybe Text
  , earningsQualityData :: Maybe [EarningsQualityPoint]
  } deriving (Eq, Show)

instance FromJSON EarningsQuality where
  parseJSON = withObject "EarningsQuality" $ \fields ->
    EarningsQuality <$> fields .:? "symbol"
    <*> fields .:? "freq"
    <*> fields .:? "data"

data EsgScore = EsgScore
  { esgScoreSymbol :: Maybe Text
  , esgScoreTotalESGScore :: Maybe Scientific
  , esgScoreEnvironmentScore :: Maybe Scientific
  , esgScoreGovernanceScore :: Maybe Scientific
  , esgScoreSocialScore :: Maybe Scientific
  , esgScoreData :: Maybe Object
  } deriving (Eq, Show)

instance FromJSON EsgScore where
  parseJSON = withObject "EsgScore" $ \fields ->
    EsgScore <$> fields .:? "symbol"
    <*> fields .:? "totalESGScore"
    <*> fields .:? "environmentScore"
    <*> fields .:? "governanceScore"
    <*> fields .:? "socialScore"
    <*> fields .:? "data"

data EsgHistoryPoint = EsgHistoryPoint
  { esgHistoryPointTotalESGScore :: Maybe Scientific
  , esgHistoryPointEnvironmentScore :: Maybe Scientific
  , esgHistoryPointGovernanceScore :: Maybe Scientific
  , esgHistoryPointSocialScore :: Maybe Scientific
  , esgHistoryPointData :: Maybe Object
  , esgHistoryPointPeriod :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON EsgHistoryPoint where
  parseJSON = withObject "EsgHistoryPoint" $ \fields ->
    EsgHistoryPoint <$> fields .:? "totalESGScore"
    <*> fields .:? "environmentScore"
    <*> fields .:? "governanceScore"
    <*> fields .:? "socialScore"
    <*> fields .:? "data"
    <*> fields .:? "period"

data EsgHistory = EsgHistory
  { esgHistorySymbol :: Maybe Text
  , esgHistoryData :: Maybe [EsgHistoryPoint]
  } deriving (Eq, Show)

instance FromJSON EsgHistory where
  parseJSON = withObject "EsgHistory" $ \fields ->
    EsgHistory <$> fields .:? "symbol"
    <*> fields .:? "data"

data CongressionalTrade = CongressionalTrade
  { congressionalTradeAmountFrom :: Maybe Scientific
  , congressionalTradeAmountTo :: Maybe Scientific
  , congressionalTradeAssetName :: Maybe Text
  , congressionalTradeFilingDate :: Maybe Text
  , congressionalTradeName :: Maybe Text
  , congressionalTradeOwnerType :: Maybe Text
  , congressionalTradePosition :: Maybe Text
  , congressionalTradeSymbol :: Maybe Text
  , congressionalTradeTransactionDate :: Maybe Text
  , congressionalTradeTransactionType :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON CongressionalTrade where
  parseJSON = withObject "CongressionalTrade" $ \fields ->
    CongressionalTrade <$> fields .:? "amountFrom"
    <*> fields .:? "amountTo"
    <*> fields .:? "assetName"
    <*> fields .:? "filingDate"
    <*> fields .:? "name"
    <*> fields .:? "ownerType"
    <*> fields .:? "position"
    <*> fields .:? "symbol"
    <*> fields .:? "transactionDate"
    <*> fields .:? "transactionType"

data CongressionalTrading = CongressionalTrading
  { congressionalTradingSymbol :: Maybe Text
  , congressionalTradingData :: Maybe [CongressionalTrade]
  } deriving (Eq, Show)

instance FromJSON CongressionalTrading where
  parseJSON = withObject "CongressionalTrading" $ \fields ->
    CongressionalTrading <$> fields .:? "symbol"
    <*> fields .:? "data"

data CovidObservation = CovidObservation
  { covidObservationState :: Maybe Text
  , covidObservationCases :: Maybe Scientific
  , covidObservationDeaths :: Maybe Scientific
  , covidObservationUpdated :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON CovidObservation where
  parseJSON = withObject "CovidObservation" $ \fields ->
    CovidObservation <$> fields .:? "state"
    <*> fields .:? "case"
    <*> fields .:? "death"
    <*> fields .:? "updated"

data EarningsCall = EarningsCall
  { earningsCallSymbol :: Maybe Text
  , earningsCallEvent :: Maybe Text
  , earningsCallTime :: Maybe Text
  , earningsCallYear :: Maybe Int64
  , earningsCallQuarter :: Maybe Int64
  , earningsCallLiveAudio :: Maybe Text
  , earningsCallRecording :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON EarningsCall where
  parseJSON = withObject "EarningsCall" $ \fields ->
    EarningsCall <$> fields .:? "symbol"
    <*> fields .:? "event"
    <*> fields .:? "time"
    <*> fields .:? "year"
    <*> fields .:? "quarter"
    <*> fields .:? "liveAudio"
    <*> fields .:? "recording"

data EarningsCallCalendar = EarningsCallCalendar
  { earningsCallCalendarEvent :: Maybe [EarningsCall]
  } deriving (Eq, Show)

instance FromJSON EarningsCallCalendar where
  parseJSON = withObject "EarningsCallCalendar" $ \fields ->
    EarningsCallCalendar <$> fields .:? "event"

data ThemeMember = ThemeMember
  { themeMemberSymbol :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON ThemeMember where
  parseJSON = withObject "ThemeMember" $ \fields ->
    ThemeMember <$> fields .:? "symbol"

data InvestmentTheme = InvestmentTheme
  { investmentThemeTheme :: Maybe Text
  , investmentThemeData :: Maybe [ThemeMember]
  } deriving (Eq, Show)

instance FromJSON InvestmentTheme where
  parseJSON = withObject "InvestmentTheme" $ \fields ->
    InvestmentTheme <$> fields .:? "theme"
    <*> fields .:? "data"

data NewsroomEntry = NewsroomEntry
  { newsroomEntryAtDate :: Maybe Text
  , newsroomEntryTitle :: Maybe Text
  , newsroomEntryFullText :: Maybe Text
  , newsroomEntryUrl :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON NewsroomEntry where
  parseJSON = withObject "NewsroomEntry" $ \fields ->
    NewsroomEntry <$> fields .:? "atDate"
    <*> fields .:? "title"
    <*> fields .:? "fullText"
    <*> fields .:? "url"

data Newsroom = Newsroom
  { newsroomSymbol :: Maybe Text
  , newsroomData :: Maybe [NewsroomEntry]
  } deriving (Eq, Show)

instance FromJSON Newsroom where
  parseJSON = withObject "Newsroom" $ \fields ->
    Newsroom <$> fields .:? "symbol"
    <*> fields .:? "data"

data RevenueBreakdownKpi = RevenueBreakdownKpi
  { revenueBreakdownKpiSymbol :: Maybe Text
  , revenueBreakdownKpiCurrency :: Maybe Text
  , revenueBreakdownKpiData :: Maybe Object
  } deriving (Eq, Show)

instance FromJSON RevenueBreakdownKpi where
  parseJSON = withObject "RevenueBreakdownKpi" $ \fields ->
    RevenueBreakdownKpi <$> fields .:? "symbol"
    <*> fields .:? "currency"
    <*> fields .:? "data"

data SocialSentimentPoint = SocialSentimentPoint
  { socialSentimentPointMention :: Maybe Int64
  , socialSentimentPointPositiveMention :: Maybe Int64
  , socialSentimentPointNegativeMention :: Maybe Int64
  , socialSentimentPointPositiveScore :: Maybe Scientific
  , socialSentimentPointNegativeScore :: Maybe Scientific
  , socialSentimentPointScore :: Maybe Scientific
  , socialSentimentPointAtTime :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON SocialSentimentPoint where
  parseJSON = withObject "SocialSentimentPoint" $ \fields ->
    SocialSentimentPoint <$> fields .:? "mention"
    <*> fields .:? "positiveMention"
    <*> fields .:? "negativeMention"
    <*> fields .:? "positiveScore"
    <*> fields .:? "negativeScore"
    <*> fields .:? "score"
    <*> fields .:? "atTime"

data SocialSentiment = SocialSentiment
  { socialSentimentSymbol :: Maybe Text
  , socialSentimentData :: Maybe [SocialSentimentPoint]
  } deriving (Eq, Show)

instance FromJSON SocialSentiment where
  parseJSON = withObject "SocialSentiment" $ \fields ->
    SocialSentiment <$> fields .:? "symbol"
    <*> fields .:? "data"

data PresentationMetadata = PresentationMetadata
  { presentationMetadataQuarter :: Maybe Int64
  , presentationMetadataYear :: Maybe Int64
  , presentationMetadataUrl :: Maybe Text
  , presentationMetadataTitle :: Maybe Text
  , presentationMetadataAtTime :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON PresentationMetadata where
  parseJSON = withObject "PresentationMetadata" $ \fields ->
    PresentationMetadata <$> fields .:? "quarter"
    <*> fields .:? "year"
    <*> fields .:? "url"
    <*> fields .:? "title"
    <*> fields .:? "atTime"

data StockPresentations = StockPresentations
  { stockPresentationsSymbol :: Maybe Text
  , stockPresentationsRes :: Maybe [PresentationMetadata]
  } deriving (Eq, Show)

instance FromJSON StockPresentations where
  parseJSON = withObject "StockPresentations" $ \fields ->
    StockPresentations <$> fields .:? "symbol"
    <*> fields .:? "res"

data SupplyRelationship = SupplyRelationship
  { supplyRelationshipSymbol :: Maybe Text
  , supplyRelationshipName :: Maybe Text
  , supplyRelationshipCountry :: Maybe Text
  , supplyRelationshipIndustry :: Maybe Text
  , supplyRelationshipCustomer :: Maybe Bool
  , supplyRelationshipSupplier :: Maybe Bool
  , supplyRelationshipOneMonthCorrelation :: Maybe Scientific
  , supplyRelationshipOneYearCorrelation :: Maybe Scientific
  , supplyRelationshipSixMonthCorrelation :: Maybe Scientific
  , supplyRelationshipThreeMonthCorrelation :: Maybe Scientific
  , supplyRelationshipTwoWeekCorrelation :: Maybe Scientific
  , supplyRelationshipTwoYearCorrelation :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON SupplyRelationship where
  parseJSON = withObject "SupplyRelationship" $ \fields ->
    SupplyRelationship <$> fields .:? "symbol"
    <*> fields .:? "name"
    <*> fields .:? "country"
    <*> fields .:? "industry"
    <*> fields .:? "customer"
    <*> fields .:? "supplier"
    <*> fields .:? "oneMonthCorrelation"
    <*> fields .:? "oneYearCorrelation"
    <*> fields .:? "sixMonthCorrelation"
    <*> fields .:? "threeMonthCorrelation"
    <*> fields .:? "twoWeekCorrelation"
    <*> fields .:? "twoYearCorrelation"

data SupplyChain = SupplyChain
  { supplyChainSymbol :: Maybe Text
  , supplyChainData :: Maybe [SupplyRelationship]
  } deriving (Eq, Show)

instance FromJSON SupplyChain where
  parseJSON = withObject "SupplyChain" $ \fields ->
    SupplyChain <$> fields .:? "symbol"
    <*> fields .:? "data"

data TranscriptSegment = TranscriptSegment
  { transcriptSegmentName :: Maybe Text
  , transcriptSegmentSpeech :: Maybe [Text]
  , transcriptSegmentSession :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON TranscriptSegment where
  parseJSON = withObject "TranscriptSegment" $ \fields ->
    TranscriptSegment <$> fields .:? "name"
    <*> fields .:? "speech"
    <*> fields .:? "session"

data CallParticipant = CallParticipant
  { callParticipantName :: Maybe Text
  , callParticipantDescription :: Maybe Text
  , callParticipantRole :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON CallParticipant where
  parseJSON = withObject "CallParticipant" $ \fields ->
    CallParticipant <$> fields .:? "name"
    <*> fields .:? "description"
    <*> fields .:? "role"

data CallTranscript = CallTranscript
  { callTranscriptSymbol :: Maybe Text
  , callTranscriptTranscript :: Maybe [TranscriptSegment]
  , callTranscriptParticipant :: Maybe [CallParticipant]
  , callTranscriptAudio :: Maybe Text
  , callTranscriptId :: Maybe Text
  , callTranscriptTitle :: Maybe Text
  , callTranscriptTime :: Maybe Text
  , callTranscriptYear :: Maybe Int64
  , callTranscriptQuarter :: Maybe Int64
  } deriving (Eq, Show)

instance FromJSON CallTranscript where
  parseJSON = withObject "CallTranscript" $ \fields ->
    CallTranscript <$> fields .:? "symbol"
    <*> fields .:? "transcript"
    <*> fields .:? "participant"
    <*> fields .:? "audio"
    <*> fields .:? "id"
    <*> fields .:? "title"
    <*> fields .:? "time"
    <*> fields .:? "year"
    <*> fields .:? "quarter"

data TranscriptMetadata = TranscriptMetadata
  { transcriptMetadataId :: Maybe Text
  , transcriptMetadataTitle :: Maybe Text
  , transcriptMetadataTime :: Maybe Text
  , transcriptMetadataYear :: Maybe Int64
  , transcriptMetadataQuarter :: Maybe Int64
  } deriving (Eq, Show)

instance FromJSON TranscriptMetadata where
  parseJSON = withObject "TranscriptMetadata" $ \fields ->
    TranscriptMetadata <$> fields .:? "id"
    <*> fields .:? "title"
    <*> fields .:? "time"
    <*> fields .:? "year"
    <*> fields .:? "quarter"

data TranscriptList = TranscriptList
  { transcriptListSymbol :: Maybe Text
  , transcriptListTranscripts :: Maybe [TranscriptMetadata]
  } deriving (Eq, Show)

instance FromJSON TranscriptList where
  parseJSON = withObject "TranscriptList" $ \fields ->
    TranscriptList <$> fields .:? "symbol"
    <*> fields .:? "transcripts"

data FilingFilterOption = FilingFilterOption
  { filingFilterOptionId :: Maybe Text
  , filingFilterOptionName :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON FilingFilterOption where
  parseJSON = withObject "FilingFilterOption" $ \fields ->
    FilingFilterOption <$> fields .:? "id"
    <*> fields .:? "name"

data InternationalFiling = InternationalFiling
  { internationalFilingSymbol :: Maybe Text
  , internationalFilingCompanyName :: Maybe Text
  , internationalFilingFiledDate :: Maybe Text
  , internationalFilingCategory :: Maybe Text
  , internationalFilingTitle :: Maybe Text
  , internationalFilingDescription :: Maybe Text
  , internationalFilingUrl :: Maybe Text
  , internationalFilingLanguage :: Maybe Text
  , internationalFilingCountry :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON InternationalFiling where
  parseJSON = withObject "InternationalFiling" $ \fields ->
    InternationalFiling <$> fields .:? "symbol"
    <*> fields .:? "companyName"
    <*> fields .:? "filedDate"
    <*> fields .:? "category"
    <*> fields .:? "title"
    <*> fields .:? "description"
    <*> fields .:? "url"
    <*> fields .:? "language"
    <*> fields .:? "country"

data FilingDocument = FilingDocument
  { filingDocumentDocumentId :: Maybe Text
  , filingDocumentTitle :: Maybe Text
  , filingDocumentHits :: Maybe Text
  , filingDocumentUrl :: Maybe Text
  , filingDocumentFormat :: Maybe Text
  , filingDocumentExcerpts :: Maybe [Object]
  } deriving (Eq, Show)

instance FromJSON FilingDocument where
  parseJSON = withObject "FilingDocument" $ \fields ->
    FilingDocument <$> fields .:? "documentId"
    <*> fields .:? "title"
    <*> fields .:? "hits"
    <*> fields .:? "url"
    <*> fields .:? "format"
    <*> fields .:? "excerpts"

data FilingExcerptSearch = FilingExcerptSearch
  { filingExcerptSearchFilingId :: Maybe Text
  , filingExcerptSearchTitle :: Maybe Text
  , filingExcerptSearchFilerId :: Maybe Text
  , filingExcerptSearchSymbol :: Maybe Value
  , filingExcerptSearchName :: Maybe Text
  , filingExcerptSearchAcceptanceDate :: Maybe Text
  , filingExcerptSearchFiledDate :: Maybe Text
  , filingExcerptSearchReportDate :: Maybe Text
  , filingExcerptSearchForm :: Maybe Text
  , filingExcerptSearchAmend :: Maybe Bool
  , filingExcerptSearchSource :: Maybe Text
  , filingExcerptSearchPageCount :: Maybe Int64
  , filingExcerptSearchDocumentCount :: Maybe Int64
  , filingExcerptSearchDocuments :: Maybe [FilingDocument]
  } deriving (Eq, Show)

instance FromJSON FilingExcerptSearch where
  parseJSON = withObject "FilingExcerptSearch" $ \fields ->
    FilingExcerptSearch <$> fields .:? "filingId"
    <*> fields .:? "title"
    <*> fields .:? "filerId"
    <*> fields .:? "symbol"
    <*> fields .:? "name"
    <*> fields .:? "acceptanceDate"
    <*> fields .:? "filedDate"
    <*> fields .:? "reportDate"
    <*> fields .:? "form"
    <*> fields .:? "amend"
    <*> fields .:? "source"
    <*> fields .:? "pageCount"
    <*> fields .:? "documentCount"
    <*> fields .:? "documents"

chatResponse :: [F.ChatMessage] -> Either ValidationError (Operation (TypedPayload ChatResponse))
chatResponse messages = typedOperation parseJSON <$> F.aiChat messages (Just False)

airlinePriceIndex :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload AirlinePriceIndex))
airlinePriceIndex args = typedGet F.AirlinePriceIndex args parseJSON

bankBranches :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload BankBranches))
bankBranches args = typedGet F.BankBranch args parseJSON

earningsQuality :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EarningsQuality))
earningsQuality args = typedGet F.CompanyEarningsQualityScore args parseJSON

esgScore :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EsgScore))
esgScore args = typedGet F.CompanyEsgScore args parseJSON

historicalEsgScores :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EsgHistory))
historicalEsgScores args = typedGet F.CompanyHistoricalEsgScore args parseJSON

congressionalTrading :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload CongressionalTrading))
congressionalTrading args = typedGet F.CongressionalTrading args parseJSON

covidUs :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload [CovidObservation]))
covidUs args = typedGet F.Covid19 args parseJSON

earningsCallLive :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload EarningsCallCalendar))
earningsCallLive args = typedGet F.EarningsCallLive args parseJSON

investmentThemes :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload InvestmentTheme))
investmentThemes args = typedGet F.InvestmentThemes args parseJSON

newsroom :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload Newsroom))
newsroom args = typedGet F.Newsroom args parseJSON

revenueBreakdownKpi :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload RevenueBreakdownKpi))
revenueBreakdownKpi args = typedGet F.RevenueBreakdown2 args parseJSON

socialSentiment :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload SocialSentiment))
socialSentiment args = typedGet F.SocialSentiment args parseJSON

stockPresentations :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload StockPresentations))
stockPresentations args = typedGet F.StockPresentation args parseJSON

supplyChain :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload SupplyChain))
supplyChain args = typedGet F.SupplyChainRelationships args parseJSON

callTranscript :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload CallTranscript))
callTranscript args = typedGet F.Transcripts args parseJSON

transcriptList :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload TranscriptList))
transcriptList args = typedGet F.TranscriptsList args parseJSON

filingFilterOptions :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload [FilingFilterOption]))
filingFilterOptions args = typedGet F.GlobalFilingsSearchFilter args parseJSON

internationalFilings :: [(Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload [InternationalFiling]))
internationalFilings args = typedGet F.InternationalFilings args parseJSON

filingExcerptSearch :: Text -> Text -> Either ValidationError (Operation (TypedPayload FilingExcerptSearch))
filingExcerptSearch query filingId = typedOperation parseJSON <$> F.searchInFiling query filingId
