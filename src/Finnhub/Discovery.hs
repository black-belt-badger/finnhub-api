{-# LANGUAGE OverloadedStrings #-}

-- | Discover instruments, exchanges, market sessions and countries.
module Finnhub.Discovery
  ( SymbolHit (..), SearchResults (..), searchSymbols
  , StockFilters (..), StockListing (..), stockSymbols
  , VenueSymbol (..), cryptoExchanges, cryptoSymbols, forexExchanges, forexSymbols
  , MarketSession (..), marketStatus
  , MarketHoliday (..), MarketHolidays (..), marketHolidays
  , CountryInfo (..), countries
  ) where

import Data.Aeson (FromJSON (parseJSON), withObject, (.:?))
import Data.Int (Int64)
import Data.Scientific (Scientific)
import Data.Text (Text)
import Finnhub (Operation, QueryValue (QueryText), ValidationError)
import qualified Finnhub as F
import Finnhub.Internal.Typed (TypedPayload, optional, textArg, typedGet)

data SymbolHit = SymbolHit
  { hitSymbol :: Maybe Text
  , hitDisplaySymbol :: Maybe Text
  , hitDescription :: Maybe Text
  , hitSecurityType :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON SymbolHit where
  parseJSON = withObject "symbol match" $ \row -> SymbolHit
    <$> row .:? "symbol" <*> row .:? "displaySymbol"
    <*> row .:? "description" <*> row .:? "type"

data SearchResults = SearchResults
  { matchCount :: Maybe Int64
  , matches :: Maybe [SymbolHit]
  } deriving (Eq, Show)

searchSymbols :: Text -> Maybe Text -> Either ValidationError (Operation (TypedPayload SearchResults))
searchSymbols query exchange =
  typedGet F.SymbolSearch (textArg "q" query : optional "exchange" QueryText exchange) $
    withObject "symbol search" $ \obj -> SearchResults <$> obj .:? "count" <*> obj .:? "result"

data StockFilters = StockFilters
  { filterMic :: Maybe Text
  , filterSecurityType :: Maybe Text
  , filterCurrency :: Maybe Text
  } deriving (Eq, Show)

data StockListing = StockListing
  { stockInstrument :: SymbolHit
  , listingMic :: Maybe Text
  , listingCurrency :: Maybe Text
  , listingFigi :: Maybe Text
  , listingShareClassFigi :: Maybe Text
  , listingSecondarySymbol :: Maybe Text
  , listingIsin :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON StockListing where
  parseJSON value = withObject "stock listing" (\row -> StockListing
    <$> parseJSON value <*> row .:? "mic" <*> row .:? "currency"
    <*> row .:? "figi" <*> row .:? "shareClassFIGI" <*> row .:? "symbol2" <*> row .:? "isin") value

stockSymbols :: Text -> StockFilters -> Either ValidationError (Operation (TypedPayload [StockListing]))
stockSymbols exchange filters = typedGet F.StockSymbols
  ([textArg "exchange" exchange] ++ optional "mic" QueryText (filterMic filters)
    ++ optional "securityType" QueryText (filterSecurityType filters)
    ++ optional "currency" QueryText (filterCurrency filters)) parseJSON

data VenueSymbol = VenueSymbol
  { venueSymbol :: Maybe Text
  , venueDisplaySymbol :: Maybe Text
  , venueDescription :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON VenueSymbol where
  parseJSON = withObject "exchange-specific symbol" $ \row -> VenueSymbol
    <$> row .:? "symbol" <*> row .:? "displaySymbol" <*> row .:? "description"

cryptoExchanges, forexExchanges :: Either ValidationError (Operation (TypedPayload [Text]))
cryptoExchanges = typedGet F.CryptoExchanges [] parseJSON
forexExchanges = typedGet F.ForexExchanges [] parseJSON

cryptoSymbols, forexSymbols :: Text -> Either ValidationError (Operation (TypedPayload [VenueSymbol]))
cryptoSymbols exchange = typedGet F.CryptoSymbols [textArg "exchange" exchange] parseJSON
forexSymbols exchange = typedGet F.ForexSymbols [textArg "exchange" exchange] parseJSON

data MarketSession = MarketSession
  { sessionExchange :: Maybe Text
  , sessionTimeZone :: Maybe Text
  , sessionName :: Maybe Text
  , sessionHoliday :: Maybe Text
  , sessionOpen :: Maybe Bool
  , sessionTimestampSeconds :: Maybe Int64
  } deriving (Eq, Show)

marketStatus :: Text -> Either ValidationError (Operation (TypedPayload MarketSession))
marketStatus exchange = typedGet F.MarketStatus [textArg "exchange" exchange] $
  withObject "market status" $ \obj -> MarketSession
    <$> obj .:? "exchange" <*> obj .:? "timezone" <*> obj .:? "session"
    <*> obj .:? "holiday" <*> obj .:? "isOpen" <*> obj .:? "t"

data MarketHoliday = Holiday
  { holidayName :: Maybe Text
  , holidayDate :: Maybe Text
  , holidayTradingHours :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON MarketHoliday where
  parseJSON = withObject "market holiday" $ \row -> Holiday
    <$> row .:? "eventName" <*> row .:? "atDate" <*> row .:? "tradingHour"

data MarketHolidays = MarketHolidays
  { holidaysExchange :: Maybe Text
  , holidaysTimeZone :: Maybe Text
  , holidays :: Maybe [MarketHoliday]
  } deriving (Eq, Show)

marketHolidays :: Text -> Either ValidationError (Operation (TypedPayload MarketHolidays))
marketHolidays exchange = typedGet F.MarketHoliday [textArg "exchange" exchange] $
  withObject "market holidays" $ \obj -> MarketHolidays
    <$> obj .:? "exchange" <*> obj .:? "timezone" <*> obj .:? "data"

data CountryInfo = CountryInfo
  { countryName :: Maybe Text
  , countryAlpha2 :: Maybe Text
  , countryAlpha3 :: Maybe Text
  , countryNumericCode :: Maybe Text
  , countryCurrency :: Maybe Text
  , countryCurrencyCode :: Maybe Text
  , countryRegion :: Maybe Text
  , countrySubregion :: Maybe Text
  , countryRating :: Maybe Text
  , countryDefaultSpread :: Maybe Scientific
  , countryRiskPremium :: Maybe Scientific
  , countryEquityRiskPremium :: Maybe Scientific
  , countryLogoUrl :: Maybe Text
  } deriving (Eq, Show)

instance FromJSON CountryInfo where
  parseJSON = withObject "country" $ \row -> CountryInfo
    <$> row .:? "country" <*> row .:? "code2" <*> row .:? "code3" <*> row .:? "codeNo"
    <*> row .:? "currency" <*> row .:? "currencyCode" <*> row .:? "region" <*> row .:? "subRegion"
    <*> row .:? "rating" <*> row .:? "defaultSpread" <*> row .:? "countryRiskPremium"
    <*> row .:? "equityRiskPremium" <*> row .:? "logo"

countries :: Either ValidationError (Operation (TypedPayload [CountryInfo]))
countries = typedGet F.Country [] parseJSON
