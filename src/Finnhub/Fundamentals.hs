{-# LANGUAGE OverloadedStrings #-}

-- | Company peers, metrics, filings and insider data.
module Finnhub.Fundamentals
  ( PeerGrouping (..), companyPeers
  , BasicFinancials (..), companyBasicFinancials
  , FilingScope (..), FilingFilter (..), Filing (..), filings
  , ReportFrequency (..), ReportFilter (..), ReportedFinancials (..), Report (..), financialsReported
  , InsiderSentiment (..), insiderSentiment
  , InsiderScope (..), InsiderTransaction (..), insiderTransactions
  ) where

import Data.Aeson (FromJSON (parseJSON), Object, withObject, (.:?))
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Finnhub (Operation, QueryValue (..), ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (DateRange, SymbolRows, TypedPayload, dateArgs, optional, textArg, typedGet)

data PeerGrouping = BySector | ByIndustry | BySubIndustry
  deriving (Eq, Show)

companyPeers :: Text -> Maybe PeerGrouping -> Either ValidationError (Operation (TypedPayload [Text]))
companyPeers ticker grouping = typedGet F.CompanyPeers
  (textArg "symbol" ticker : optional "grouping" (QueryText . name) grouping) parseJSON
  where
    name BySector = "sector"
    name ByIndustry = "industry"
    name BySubIndustry = "subIndustry"

-- | Metric keys and series group names are provider-defined. Their complete
-- JSON values preserve zeros, units, labels and future fields.
data BasicFinancials = BasicFinancials
  { metricsSymbol :: Maybe Text
  , metricsType :: Maybe Text
  , metrics :: Maybe Object
  , metricSeries :: Maybe Object
  } deriving (Eq, Show)

companyBasicFinancials :: Text -> Either ValidationError (Operation (TypedPayload BasicFinancials))
companyBasicFinancials ticker =
  typedGet F.CompanyBasicFinancials [textArg "symbol" ticker, textArg "metric" "all"] $
    withObject "basic financials" $ \obj -> BasicFinancials
      <$> obj .:? "symbol" <*> obj .:? "metricType" <*> obj .:? "metric" <*> obj .:? "series"

-- | Select one published identifier, or let the provider choose the issuer.
-- For filings, 'AllFilers' selects the latest results across issuers.
data FilingScope = AllFilers | FilingSymbol Text | FilingCik Text | FilingAccession Text
  deriving (Eq, Show)

filingArgs :: FilingScope -> [(Text, QueryValue)]
filingArgs scope = case scope of
  AllFilers -> []
  FilingSymbol ticker -> [textArg "symbol" ticker]
  FilingCik cik -> [textArg "cik" cik]
  FilingAccession accession -> [textArg "accessNumber" accession]

data FilingFilter = FilingFilter
  { filingsScope :: FilingScope
  , filingsForm :: Maybe Text
  , filingsFrom :: Maybe Day
  , filingsTo :: Maybe Day
  } deriving (Eq, Show)

data Filing = Filing
  { filingAccession :: Maybe Text
  , filingSymbol :: Maybe Text
  , filingCik :: Maybe Text
  , filingForm :: Maybe Text
  , filingDate :: Maybe Text
  , filingAcceptanceDate :: Maybe Text
  , filingReportUrl :: Maybe Text
  , filingUrl :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON Filing where
  parseJSON = withObject "filing" $ \row -> Filing
    <$> row .:? "accessNumber" <*> row .:? "symbol" <*> row .:? "cik" <*> row .:? "form"
    <*> row .:? "filedDate" <*> row .:? "acceptedDate" <*> row .:? "reportUrl" <*> row .:? "filingUrl"

-- | The provider documents up to 250 filings per request and supplies no
-- cursor here. Use date bounds to narrow the request.
filings :: FilingFilter -> Either ValidationError (Operation (TypedPayload [Filing]))
filings filters = typedGet F.Filings
  (filingArgs (filingsScope filters) ++ optional "form" QueryText (filingsForm filters)
    ++ optional "from" QueryDate (filingsFrom filters) ++ optional "to" QueryDate (filingsTo filters)) parseJSON

data ReportFrequency = AnnualReports | QuarterlyReports
  deriving (Eq, Show)

data ReportFilter = ReportFilter
  { reportsScope :: FilingScope
  , reportsFrequency :: Maybe ReportFrequency
  , reportsFrom :: Maybe Day
  , reportsTo :: Maybe Day
  } deriving (Eq, Show)

data ReportedFinancials = ReportedFinancials
  { reportedSymbol :: Maybe Text
  , reportedCik :: Maybe Text
  , reportedRows :: Maybe [Report]
  } deriving (Eq, Show)

data Report = Report
  { reportAccession :: Maybe Text
  , reportSymbol :: Maybe Text
  , reportCik :: Maybe Text
  , reportYear :: Maybe Int64
  , reportQuarter :: Maybe Int64
  , reportForm :: Maybe Text
  , reportStart :: Maybe Text
  , reportEnd :: Maybe Text
  , reportFiled :: Maybe Text
  , reportAccepted :: Maybe Text
  , reportSections :: Maybe Object
  } deriving (Eq, Show)

instance FromJSON Report where
  parseJSON = withObject "financial report" $ \row -> Report
    <$> row .:? "accessNumber" <*> row .:? "symbol" <*> row .:? "cik" <*> row .:? "year"
    <*> row .:? "quarter" <*> row .:? "form" <*> row .:? "startDate" <*> row .:? "endDate"
    <*> row .:? "filedDate" <*> row .:? "acceptedDate" <*> row .:? "report"

financialsReported :: ReportFilter -> Either ValidationError (Operation (TypedPayload ReportedFinancials))
financialsReported filters = typedGet F.FinancialsReported args $
  withObject "reported financials" $ \obj -> ReportedFinancials
    <$> obj .:? "symbol" <*> obj .:? "cik" <*> obj .:? "data"
  where
    args = filingArgs (reportsScope filters) ++ optional "freq" (QueryText . frequency) (reportsFrequency filters)
      ++ optional "from" QueryDate (reportsFrom filters) ++ optional "to" QueryDate (reportsTo filters)
    frequency AnnualReports = "annual"
    frequency QuarterlyReports = "quarterly"

data InsiderSentiment = InsiderSentiment
  { sentimentSymbol :: Maybe Text
  , sentimentYear :: Maybe Int64
  , sentimentMonth :: Maybe Int64
  , sentimentChange :: Maybe Int64
  , sentimentMspr :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON InsiderSentiment where
  parseJSON = withObject "insider sentiment" $ \row -> InsiderSentiment
    <$> row .:? "symbol" <*> row .:? "year" <*> row .:? "month" <*> row .:? "change" <*> row .:? "mspr"

insiderSentiment :: Text -> DateRange -> Either ValidationError (Operation (TypedPayload (SymbolRows InsiderSentiment)))
insiderSentiment ticker range = typedGet F.InsiderSentiment (textArg "symbol" ticker : dateArgs range) parseJSON

data InsiderScope = LatestTransactions | TransactionsFor Text
  deriving (Eq, Show)

data InsiderTransaction = InsiderTransaction
  { transactionSymbol :: Maybe Text
  , insiderName :: Maybe Text
  , insiderShares :: Maybe Int64
  , insiderShareChange :: Maybe Int64
  , insiderFilingDate :: Maybe Text
  , insiderTransactionDate :: Maybe Text
  , insiderTransactionPrice :: Maybe Scientific
  , insiderTransactionCode :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON InsiderTransaction where
  parseJSON = withObject "insider transaction" $ \row -> InsiderTransaction
    <$> row .:? "symbol" <*> row .:? "name" <*> row .:? "share" <*> row .:? "change"
    <*> row .:? "filingDate" <*> row .:? "transactionDate"
    <*> row .:? "transactionPrice" <*> row .:? "transactionCode"

-- | 'LatestTransactions' sends the required, empty symbol. The provider
-- documents up to 100 transactions per request and supplies no cursor.
insiderTransactions
  :: InsiderScope -> Maybe Day -> Maybe Day
  -> Either ValidationError (Operation (TypedPayload (SymbolRows InsiderTransaction)))
insiderTransactions scope from to = do
  ticker <- case scope of
    LatestTransactions -> Right ""
    TransactionsFor name -> name <$ F.symbol name
  typedGet F.InsiderTransactions
    (textArg "symbol" ticker : optional "from" QueryDate from ++ optional "to" QueryDate to) parseJSON
