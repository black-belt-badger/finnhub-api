{-# LANGUAGE OverloadedStrings #-}

-- | News, earnings and IPO queries with typed response views.
module Finnhub.Events
  ( NewsCategory (..), NewsArticle (..), marketNews, companyNews
  , EarningsFilter (..), EarningsCalendar (..), EarningsEvent (..), earningsCalendar
  , EarningsSurprise (..), companyEarnings
  , Recommendation (..), recommendationTrends
  , IpoEvent (..), IpoCalendar (..), ipoCalendar
  ) where

import Data.Aeson (FromJSON (parseJSON), withObject, (.:?))
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Data.Time.Calendar (Day)
import Finnhub (Operation, QueryValue (..), ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (DateRange, TypedPayload, dateArgs, optional, textArg, typedGet)

data NewsCategory = GeneralNews | ForexNews | CryptoNews | MergerNews
  deriving (Eq, Show)

data NewsArticle = NewsArticle
  { articleId :: Maybe Int64
  , articleTimestampSeconds :: Maybe Int64
  , articleCategory :: Maybe Text
  , articleHeadline :: Maybe Text
  , articleImageUrl :: Maybe Text
  , articleRelated :: Maybe Text
  , articleSource :: Maybe Text
  , articleSummary :: Maybe Text
  , articleUrl :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON NewsArticle where
  parseJSON = withObject "news article" $ \row -> NewsArticle
    <$> row .:? "id" <*> row .:? "datetime" <*> row .:? "category"
    <*> row .:? "headline" <*> row .:? "image" <*> row .:? "related"
    <*> row .:? "source" <*> row .:? "summary" <*> row .:? "url"

marketNews :: NewsCategory -> Maybe Int64 -> Either ValidationError (Operation (TypedPayload [NewsArticle]))
marketNews category afterId = typedGet F.MarketNews
  (textArg "category" categoryName : optional "minId" QueryInteger afterId) parseJSON
  where
    categoryName = case category of
      GeneralNews -> "general"
      ForexNews -> "forex"
      CryptoNews -> "crypto"
      MergerNews -> "merger"

companyNews :: Text -> DateRange -> Either ValidationError (Operation (TypedPayload [NewsArticle]))
companyNews ticker range = typedGet F.CompanyNews (textArg "symbol" ticker : dateArgs range) parseJSON

data EarningsFilter = EarningsFilter
  { earningsFrom :: Maybe Day
  , earningsTo :: Maybe Day
  , earningsSymbolFilter :: Maybe Text
  , earningsInternational :: Maybe Bool
  } deriving (Eq, Show)

newtype EarningsCalendar = EarningsCalendar { earningsEvents :: Maybe [EarningsEvent] }
  deriving (Eq, Show)

data EarningsEvent = EarningsEvent
  { eventSymbol :: Maybe Text
  , eventDate :: Maybe Text
  , eventSession :: Maybe Text
  , eventYear :: Maybe Int64
  , eventQuarter :: Maybe Int64
  , eventEpsEstimate :: Maybe Scientific
  , eventEpsActual :: Maybe Scientific
  , eventRevenueEstimate :: Maybe Scientific
  , eventRevenueActual :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON EarningsEvent where
  parseJSON = withObject "earnings event" $ \row -> EarningsEvent
    <$> row .:? "symbol" <*> row .:? "date" <*> row .:? "hour" <*> row .:? "year" <*> row .:? "quarter"
    <*> row .:? "epsEstimate" <*> row .:? "epsActual" <*> row .:? "revenueEstimate" <*> row .:? "revenueActual"

earningsCalendar :: EarningsFilter -> Either ValidationError (Operation (TypedPayload EarningsCalendar))
earningsCalendar filters = typedGet F.EarningsCalendar args $
  withObject "earnings calendar" $ \obj -> EarningsCalendar <$> obj .:? "earningsCalendar"
  where
    args = optional "from" QueryDate (earningsFrom filters)
      ++ optional "to" QueryDate (earningsTo filters)
      ++ optional "symbol" QueryText (earningsSymbolFilter filters)
      ++ optional "international" QueryBoolean (earningsInternational filters)

data EarningsSurprise = EarningsSurprise
  { surpriseSymbol :: Maybe Text
  , surprisePeriod :: Maybe Text
  , surpriseYear :: Maybe Int64
  , surpriseQuarter :: Maybe Int64
  , surpriseActual :: Maybe Scientific
  , surpriseEstimate :: Maybe Scientific
  , surpriseAmount :: Maybe Scientific
  , surprisePercent :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON EarningsSurprise where
  parseJSON = withObject "earnings surprise" $ \row -> EarningsSurprise
    <$> row .:? "symbol" <*> row .:? "period" <*> row .:? "year" <*> row .:? "quarter"
    <*> row .:? "actual" <*> row .:? "estimate" <*> row .:? "surprise" <*> row .:? "surprisePercent"

companyEarnings :: Text -> Maybe Int64 -> Either ValidationError (Operation (TypedPayload [EarningsSurprise]))
companyEarnings ticker limit = typedGet F.CompanyEarnings
  (textArg "symbol" ticker : optional "limit" QueryInteger limit) parseJSON

data Recommendation = Recommendation
  { recommendationSymbol :: Maybe Text
  , recommendationPeriod :: Maybe Text
  , recommendationStrongBuy :: Maybe Int64
  , recommendationBuy :: Maybe Int64
  , recommendationHold :: Maybe Int64
  , recommendationSell :: Maybe Int64
  , recommendationStrongSell :: Maybe Int64
  } deriving (Eq, Show)

instance FromJSON Recommendation where
  parseJSON = withObject "recommendation" $ \row -> Recommendation
    <$> row .:? "symbol" <*> row .:? "period" <*> row .:? "strongBuy" <*> row .:? "buy"
    <*> row .:? "hold" <*> row .:? "sell" <*> row .:? "strongSell"

recommendationTrends :: Text -> Either ValidationError (Operation (TypedPayload [Recommendation]))
recommendationTrends ticker = typedGet F.RecommendationTrends [textArg "symbol" ticker] parseJSON

data IpoEvent = IpoEvent
  { ipoSymbol :: Maybe Text
  , ipoDate :: Maybe Text
  , ipoExchange :: Maybe Text
  , ipoName :: Maybe Text
  , ipoStatus :: Maybe Text
  , ipoPriceDescription :: Maybe Text
  , ipoNumberOfShares :: Maybe Scientific
  , ipoTotalSharesValue :: Maybe Scientific
  } deriving (Eq, Show)

instance FromJSON IpoEvent where
  parseJSON = withObject "IPO event" $ \row -> IpoEvent
    <$> row .:? "symbol" <*> row .:? "date" <*> row .:? "exchange" <*> row .:? "name"
    <*> row .:? "status" <*> row .:? "price" <*> row .:? "numberOfShares" <*> row .:? "totalSharesValue"

newtype IpoCalendar = IpoCalendar { ipoEvents :: Maybe [IpoEvent] }
  deriving (Eq, Show)

ipoCalendar :: DateRange -> Either ValidationError (Operation (TypedPayload IpoCalendar))
ipoCalendar range = typedGet F.IpoCalendar (dateArgs range) $
  withObject "IPO calendar" $ \obj -> IpoCalendar <$> obj .:? "ipoCalendar"
