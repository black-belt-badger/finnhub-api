{-# LANGUAGE OverloadedStrings #-}

module Finnhub.Internal.RestCatalog
  ( RestEndpoint (..)
  , QueryParameter (..)
  , QueryKind (..)
  , QueryRule (..)
  , EndpointDefinition (..)
  , ResultShape (..)
  , Alignment (..)
  , Shape (..)
  , definition
  , aiChatDefinition
  , inFilingDefinition
  ) where

import Data.Int (Int64)
import Data.Text (Text)
import Finnhub.Internal.Operation

-- | Additional REST endpoint identifiers. Profile, quote and global filings
-- have dedicated constructors in the main API.
data RestEndpoint
  = FdaCommitteeMeetingCalendar
  | StockLobbying
  | StockUsaSpending
  | StockUsptoPatent
  | StockVisaApplication
  | CryptoExchanges
  | CryptoSymbols
  | Country
  | ForexExchanges
  | ForexSymbols
  | EarningsCalendar
  | CompanyEarnings
  | RecommendationTrends
  | IpoCalendar
  | CompanyNews
  | MarketNews
  | SymbolSearch
  | Filings
  | FinancialsReported
  | InsiderSentiment
  | InsiderTransactions
  | MarketHoliday
  | MarketStatus
  | CompanyBasicFinancials
  | CompanyPeers
  | StockSymbols
  | AirlinePriceIndex
  | BankBranch
  | Covid19
  | CongressionalTrading
  | EarningsCallLive
  | CompanyEarningsQualityScore
  | CompanyEsgScore
  | CompanyHistoricalEsgScore
  | InvestmentThemes
  | StockPresentation
  | SocialSentiment
  | SupplyChainRelationships
  | Transcripts
  | TranscriptsList
  | BondPrice
  | BondProfile
  | BondTick
  | BondYieldCurve
  | CryptoCandles
  | CryptoProfile
  | EtfsAllocation
  | EtfsCountryExposure
  | EtfsHoldings
  | EtfsProfile
  | EtfsSectorExposure
  | IndicesConstituents
  | EconomicCalendar
  | EconomicData
  | EconomicCode
  | Newsroom
  | RevenueBreakdown2
  | ForexCandles
  | ForexRates
  | GlobalFilingsSearchFilter
  | InternationalFilings
  | MutualFundCountryExposure
  | MutualFundEet
  | MutualFundEetPai
  | MutualFundHoldings
  | MutualFundProfile
  | MutualFundSectorExposure
  | CompanyCapexEstimates
  | CompanyDpsEstimates
  | CompanyEbitEstimates
  | CompanyEbitdaEstimates
  | CompanyEpsEstimates
  | CompanyFcfEstimates
  | CompanyGrossIncomeEstimates
  | HistoricalPriceTarget
  | CompanyNetIncomeEstimates
  | CompanyOcfEstimates
  | CompanyPretaxIncomeEstimates
  | PriceTarget
  | CompanyRevenueEstimates
  | UpgradeDowngrade
  | IsinChange
  | SymbolChange
  | InstitutionalOwnership
  | InstitutionalPortfolio
  | InstitutionalProfile
  | NewsSentiment
  | PressReleases
  | SectorMetric
  | StockDividends
  | CompanyExecutive
  | FilingsSentiment
  | Financials
  | FundOwnership
  | HistoricalEmployeeCount
  | HistoricalMarketCap
  | Ownership
  | PriceMetrics
  | LegacyCompanyProfile
  | RevenueBreakdown
  | SimilarityIndex
  | StockNbbo
  | StockBidask
  | StockCandles
  | StockBasicDividends
  | StockSplits
  | StockTick
  | TechnicalIndicator
  | PatternRecognition
  | SupportResistance
  | AggregateIndicator
  deriving (Bounded, Enum, Eq, Ord, Show)

data QueryKind
  = TextParameter Bool -- ^ Whether the endpoint accepts an explicit empty value.
  | ChoiceParameter [Text]
  | DateParameter
  | IntegerParameter (Maybe Int64) -- ^ Optional inclusive lower bound.
  | IntegerRange Int64 Int64 -- ^ Inclusive lower and upper bounds.
  | BooleanParameter
  deriving (Eq, Show)

data QueryParameter = QueryParameter
  { queryKey :: Text
  , queryRequired :: Bool
  , queryKind :: QueryKind
  } deriving (Eq, Show)

data QueryRule
  = AtLeastOne [Text]
  | ExactlyOne [Text]
  | AtMostOne [Text]
  | WhenChoice Text Text Text [Text]
  deriving (Eq, Show)

data EndpointDefinition = EndpointDefinition
  { endpointContract :: Contract
  , endpointQuery :: [QueryParameter]
  , endpointRules :: [QueryRule]
  , endpointResponse :: ResultShape
  }

data ResultShape
  = ResultValue Shape
  | ResultFields Shape [Text] -- ^ Fields that can establish observations or explicit absence.
  | ResultStatus Shape [Text] -- ^ Collection with an explicit data status.
  | ResultAligned Shape Alignment

data Alignment
  = CountedPage [Text] [Text] -- ^ Required and optional columns in a counted page.
  | BondBarSeries
  | CandleSeries

data Shape
  = TextShape
  | IntegerShape
  | NumberShape
  | NumberOrTextShape
  | BooleanShape
  | UnspecifiedShape
  | DynamicObject
  | ObjectOrTextShape
  | ArrayShape Shape
  | ObjectShape [(Text, Shape)]

definition :: RestEndpoint -> EndpointDefinition
definition endpoint = case endpoint of
  FdaCommitteeMeetingCalendar ->
    get "fda-committee-meeting-calendar" ["fda-advisory-committee-calendar"] "Alternative Data"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/fda-committee-meeting-calendar"
      []
      []
      (ResultValue (ArrayShape shapeFDAComitteeMeeting))
  StockLobbying ->
    get "stock-lobbying" ["stock", "lobbying"] "Alternative Data"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/stock-lobbying"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeLobbyingResult ["data"])
  StockUsaSpending ->
    get "stock-usa-spending" ["stock", "usa-spending"] "Alternative Data"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/stock-usa-spending"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeUsaSpendingResult ["data"])
  StockUsptoPatent ->
    get "stock-uspto-patent" ["stock", "uspto-patent"] "Alternative Data"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/stock-uspto-patent"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeUsptoPatentResult ["data"])
  StockVisaApplication ->
    get "stock-visa-application" ["stock", "visa-application"] "Alternative Data"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/stock-visa-application"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeVisaApplicationResult ["data"])
  CryptoExchanges ->
    get "crypto-exchanges" ["crypto", "exchange"] "Crypto"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/crypto-exchanges"
      []
      []
      (ResultValue (ArrayShape TextShape))
  CryptoSymbols ->
    get "crypto-symbols" ["crypto", "symbol"] "Crypto"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/crypto-symbols"
      [ QueryParameter "exchange" True (TextParameter False)
      ]
      []
      (ResultValue (ArrayShape shapeCryptoSymbol))
  Country ->
    get "country" ["country"] "Economic"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/country"
      []
      []
      (ResultValue (ArrayShape shapeCountryMetadata))
  ForexExchanges ->
    get "forex-exchanges" ["forex", "exchange"] "Forex"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/forex-exchanges"
      []
      []
      (ResultValue (ArrayShape TextShape))
  ForexSymbols ->
    get "forex-symbols" ["forex", "symbol"] "Forex"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/forex-symbols"
      [ QueryParameter "exchange" True (TextParameter False)
      ]
      []
      (ResultValue (ArrayShape shapeForexSymbol))
  EarningsCalendar ->
    get "earnings-calendar" ["calendar", "earnings"] "Stock Estimates"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/earnings-calendar"
      [ QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      , QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "international" False BooleanParameter
      ]
      []
      (ResultFields shapeEarningsCalendar ["earningsCalendar"])
  CompanyEarnings ->
    get "company-earnings" ["stock", "earnings"] "Stock Estimates"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/company-earnings"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "limit" False (IntegerParameter (Just 1))
      ]
      []
      (ResultValue (ArrayShape shapeEarningResult))
  RecommendationTrends ->
    get "recommendation-trends" ["stock", "recommendation"] "Stock Estimates"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/recommendation-trends"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultValue (ArrayShape shapeRecommendationTrend))
  IpoCalendar ->
    get "ipo-calendar" ["calendar", "ipo"] "Stock Fundamentals"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/ipo-calendar"
      [ QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeIPOCalendar ["ipoCalendar"])
  CompanyNews ->
    get "company-news" ["company-news"] "Stock Fundamentals"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/company-news"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultValue (ArrayShape shapeCompanyNews))
  MarketNews ->
    get "market-news" ["news"] "Stock Fundamentals"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/market-news"
      [ QueryParameter "category" True (ChoiceParameter ["general", "forex", "crypto", "merger"])
      , QueryParameter "minId" False (IntegerParameter (Just 0))
      ]
      []
      (ResultValue (ArrayShape shapeMarketNews))
  SymbolSearch ->
    get "symbol-search" ["search"] "Stock Fundamentals"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/symbol-search"
      [ QueryParameter "q" True (TextParameter False)
      , QueryParameter "exchange" False (TextParameter False)
      ]
      []
      (ResultFields shapeSymbolLookup ["result"])
  Filings ->
    get "filings" ["stock", "filings"] "Stock Fundamentals"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/filings"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "cik" False (TextParameter False)
      , QueryParameter "accessNumber" False (TextParameter False)
      , QueryParameter "form" False (TextParameter False)
      , QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      ]
      []
      (ResultValue (ArrayShape shapeFiling))
  FinancialsReported ->
    get "financials-reported" ["stock", "financials-reported"] "Stock Fundamentals"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/financials-reported"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "cik" False (TextParameter False)
      , QueryParameter "accessNumber" False (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      , QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      ]
      []
      (ResultFields shapeFinancialsAsReported ["data"])
  InsiderSentiment ->
    get "insider-sentiment" ["stock", "insider-sentiment"] "Stock Fundamentals"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/insider-sentiment"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeInsiderSentiments ["data"])
  InsiderTransactions ->
    get "insider-transactions" ["stock", "insider-transactions"] "Stock Fundamentals"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/insider-transactions"
      [ QueryParameter "symbol" True (TextParameter True)
      , QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      ]
      []
      (ResultFields shapeInsiderTransactions ["data"])
  MarketHoliday ->
    get "market-holiday" ["stock", "market-holiday"] "Stock Fundamentals"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/market-holiday"
      [ QueryParameter "exchange" True (TextParameter False)
      ]
      []
      (ResultFields shapeMarketHoliday ["data"])
  MarketStatus ->
    get "market-status" ["stock", "market-status"] "Stock Fundamentals"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/market-status"
      [ QueryParameter "exchange" True (TextParameter False)
      ]
      []
      (ResultFields shapeMarketStatus ["isOpen", "session", "holiday"])
  CompanyBasicFinancials ->
    get "company-basic-financials" ["stock", "metric"] "Stock Fundamentals"
      FreeWithinLimits Listed "https://finnhub.io/docs/api/company-basic-financials"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "metric" True (ChoiceParameter ["all"])
      ]
      []
      (ResultFields shapeBasicFinancials ["metric", "series"])
  CompanyPeers ->
    get "company-peers" ["stock", "peers"] "Stock Fundamentals"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/company-peers"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "grouping" False (ChoiceParameter ["sector", "industry", "subIndustry"])
      ]
      []
      (ResultValue (ArrayShape TextShape))
  StockSymbols ->
    get "stock-symbols" ["stock", "symbol"] "Stock Fundamentals"
      AccessUnconfirmed Listed "https://finnhub.io/docs/api/stock-symbols"
      [ QueryParameter "exchange" True (TextParameter False)
      , QueryParameter "mic" False (TextParameter False)
      , QueryParameter "securityType" False (TextParameter False)
      , QueryParameter "currency" False (TextParameter False)
      ]
      []
      (ResultValue (ArrayShape shapeStockSymbol))
  AirlinePriceIndex ->
    get "airline-price-index" ["airline", "price-index"] "Alternative Data"
      AccessUnconfirmed OutsideMenu "https://finnhub.io/docs/api/airline-price-index"
      [ QueryParameter "airline" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeAirlinePriceIndexData ["data"])
  BankBranch ->
    get "bank-branch" ["bank-branch"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/bank-branch-api"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeBankBranchRes ["data"])
  Covid19 ->
    get "covid-19" ["covid19", "us"] "Alternative Data"
      AccessUnconfirmed OutsideMenu "https://finnhub.io/docs/api/covid-19"
      []
      []
      (ResultValue (ArrayShape shapeCovidInfo))
  CongressionalTrading ->
    get "congressional-trading" ["stock", "congressional-trading"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/congressional-trading"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeCongressionalTrading ["data"])
  EarningsCallLive ->
    get "earnings-call-live" ["stock", "earnings-call-live"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/earnings-call-live-api"
      [ QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      , QueryParameter "symbol" False (TextParameter False)
      ]
      []
      (ResultFields shapeEarningsCallLive ["event"])
  CompanyEarningsQualityScore ->
    get "company-earnings-quality-score" ["stock", "earnings-quality-score"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/company-earnings-quality-score-api"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" True (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeCompanyEarningsQualityScore ["data"])
  CompanyEsgScore ->
    get "company-esg-score" ["stock", "esg"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/company-esg-score-api"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeCompanyESG ["totalESGScore", "environmentScore", "governanceScore", "socialScore", "data"])
  CompanyHistoricalEsgScore ->
    get "company-historical-esg-score" ["stock", "historical-esg"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/company-historical-esg-score-api"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeHistoricalCompanyESG ["data"])
  InvestmentThemes ->
    get "investment-themes" ["stock", "investment-theme"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/investment-themes-thematic-investing"
      [ QueryParameter "theme" True (TextParameter False)
      ]
      []
      (ResultFields shapeInvestmentThemes ["data"])
  StockPresentation ->
    get "stock-presentation" ["stock", "presentation"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/stock-presentation-slide-api"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeStockPresentation ["res"])
  SocialSentiment ->
    get "social-sentiment" ["stock", "social-sentiment"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/social-sentiment"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      ]
      []
      (ResultFields shapeSocialSentiment ["data"])
  SupplyChainRelationships ->
    get "supply-chain-relationships" ["stock", "supply-chain"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/supply-chain-relationships"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeSupplyChainRelationships ["data"])
  Transcripts ->
    get "transcripts" ["stock", "transcripts"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/earnings-call-transcripts-api"
      [ QueryParameter "id" True (TextParameter False)
      ]
      []
      (ResultFields shapeEarningsCallTranscripts ["transcript"])
  TranscriptsList ->
    get "transcripts-list" ["stock", "transcripts", "list"] "Alternative Data"
      Paid Listed "https://finnhub.io/docs/api/transcripts-list"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeEarningsCallTranscriptsList ["transcripts"])
  BondPrice ->
    get "bond-price" ["bond", "price"] "Bonds"
      Paid Listed "https://finnhub.io/docs/api/bond-price"
      [ QueryParameter "isin" True (TextParameter False)
      , QueryParameter "from" True (IntegerParameter (Just 0))
      , QueryParameter "to" True (IntegerParameter (Just 0))
      ]
      []
      (ResultAligned shapeBondCandles BondBarSeries)
  BondProfile ->
    get "bond-profile" ["bond", "profile"] "Bonds"
      Paid Listed "https://finnhub.io/docs/api/bond-profile"
      [ QueryParameter "isin" False (TextParameter False)
      , QueryParameter "cusip" False (TextParameter False)
      , QueryParameter "figi" False (TextParameter False)
      ]
      [AtLeastOne ["isin", "cusip", "figi"]]
      (ResultValue shapeBondProfile)
  BondTick ->
    get "bond-tick" ["bond", "tick"] "Bonds"
      Paid Listed "https://finnhub.io/docs/api/bond-tick"
      [ QueryParameter "isin" True (TextParameter False)
      , QueryParameter "date" True DateParameter
      , tickPageLimit
      , QueryParameter "skip" True (IntegerParameter (Just 0))
      , QueryParameter "exchange" True (ChoiceParameter ["trace"])
      , QueryParameter "format" False (ChoiceParameter ["json"])
      ]
      []
      (ResultAligned shapeBondTickData (CountedPage ["p", "t"] ["v", "y", "si", "cp", "rp", "ats", "c"]))
  BondYieldCurve ->
    get "bond-yield-curve" ["bond", "yield-curve"] "Bonds"
      Paid Listed "https://finnhub.io/docs/api/bond-yield-curve"
      [ QueryParameter "code" True (TextParameter False)
      ]
      []
      (ResultFields shapeBondYieldCurve ["data"])
  CryptoCandles ->
    get "crypto-candles" ["crypto", "candle"] "Crypto"
      Paid Listed "https://finnhub.io/docs/api/crypto-candles"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "resolution" True (ChoiceParameter ["1", "5", "15", "30", "60", "D", "W", "M"])
      , QueryParameter "from" True (IntegerParameter (Just 0))
      , QueryParameter "to" True (IntegerParameter (Just 0))
      ]
      []
      (ResultAligned shapeCryptoCandles CandleSeries)
  CryptoProfile ->
    get "crypto-profile" ["crypto", "profile"] "Crypto"
      Paid Listed "https://finnhub.io/docs/api/crypto-profile"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultValue shapeCryptoProfile)
  EtfsAllocation ->
    get "etfs-allocation" ["etf", "allocation"] "ETFs & Indices"
      Paid Listed "https://finnhub.io/docs/api/etfs-allocation"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      ]
      [AtLeastOne ["symbol", "isin"]]
      (ResultValue shapeETFsAllocation)
  EtfsCountryExposure ->
    get "etfs-country-exposure" ["etf", "country"] "ETFs & Indices"
      Paid Listed "https://finnhub.io/docs/api/etfs-country-exposure"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      ]
      [AtLeastOne ["symbol", "isin"]]
      (ResultFields shapeETFsCountryExposure ["countryExposure"])
  EtfsHoldings ->
    get "etfs-holdings" ["etf", "holdings"] "ETFs & Indices"
      Paid Listed "https://finnhub.io/docs/api/etfs-holdings"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      , QueryParameter "skip" False (IntegerParameter (Just 0))
      , QueryParameter "date" False DateParameter
      ]
      [AtLeastOne ["symbol", "isin"], AtMostOne ["date", "skip"]]
      (ResultFields shapeETFsHoldings ["holdings"])
  EtfsProfile ->
    get "etfs-profile" ["etf", "profile"] "ETFs & Indices"
      Paid Listed "https://finnhub.io/docs/api/etfs-profile"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      ]
      [AtLeastOne ["symbol", "isin"]]
      (ResultFields shapeETFsProfile ["profile"])
  EtfsSectorExposure ->
    get "etfs-sector-exposure" ["etf", "sector"] "ETFs & Indices"
      Paid Listed "https://finnhub.io/docs/api/etfs-sector-exposure"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      ]
      [AtLeastOne ["symbol", "isin"]]
      (ResultFields shapeETFsSectorExposure ["sectorExposure"])
  IndicesConstituents ->
    get "indices-constituents" ["index", "constituents"] "ETFs & Indices"
      Paid Listed "https://finnhub.io/docs/api/indices-constituents"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeIndicesConstituents ["constituents", "constituentsBreakdown"])
  EconomicCalendar ->
    get "economic-calendar" ["calendar", "economic"] "Economic"
      Paid Listed "https://finnhub.io/docs/api/economic-calendar"
      [ QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      ]
      []
      (ResultFields shapeEconomicCalendar ["economicCalendar"])
  EconomicData ->
    get "economic-data" ["economic"] "Economic"
      Paid Listed "https://finnhub.io/docs/api/economic-data"
      [ QueryParameter "code" True (TextParameter False)
      ]
      []
      (ResultFields shapeEconomicData ["data"])
  EconomicCode ->
    get "economic-code" ["economic", "code"] "Economic"
      Paid Listed "https://finnhub.io/docs/api/economic-code"
      []
      []
      (ResultValue (ArrayShape shapeEconomicCode))
  Newsroom ->
    get "newsroom" ["stock", "newsroom"] "Enterprise data"
      Paid Listed "https://finnhub.io/docs/api/stock-newsroom"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      ]
      []
      (ResultFields shapeNewsroom ["data"])
  RevenueBreakdown2 ->
    get "revenue-breakdown2" ["stock", "revenue-breakdown2"] "Enterprise data"
      Paid Listed "https://finnhub.io/docs/api/revenue-breakdown-kpi-api"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultValue shapeRevenueBreakdown2)
  ForexCandles ->
    get "forex-candles" ["forex", "candle"] "Forex"
      Paid Listed "https://finnhub.io/docs/api/forex-candles"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "resolution" True (ChoiceParameter ["1", "5", "15", "30", "60", "D", "W", "M"])
      , QueryParameter "from" True (IntegerParameter (Just 0))
      , QueryParameter "to" True (IntegerParameter (Just 0))
      ]
      []
      (ResultAligned shapeForexCandles CandleSeries)
  ForexRates ->
    get "forex-rates" ["forex", "rates"] "Forex"
      Paid Listed "https://finnhub.io/docs/api/forex-rates"
      [ QueryParameter "base" False (TextParameter False)
      , QueryParameter "date" False DateParameter
      ]
      []
      (ResultFields shapeForexrates ["quote"])
  GlobalFilingsSearchFilter ->
    get "global-filings-search-filter" ["global-filings", "filter"] "Global Filings Search"
      Paid Listed "https://finnhub.io/docs/api/global-filings-search-filter"
      [ QueryParameter "field" True (ChoiceParameter ["countries", "exchanges", "exhibits", "forms", "gics", "naics", "caps", "acts", "sort"])
      , QueryParameter "source" False (TextParameter False)
      ]
      []
      (ResultValue (ArrayShape shapeSearchFilter))
  InternationalFilings ->
    get "international-filings" ["stock", "international-filings"] "Global Filings Search"
      ApprovalRequired Listed "https://finnhub.io/docs/api/international-filings"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "country" False (TextParameter False)
      , QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      ]
      []
      (ResultValue (ArrayShape shapeInternationalFiling))
  MutualFundCountryExposure ->
    get "mutual-fund-country-exposure" ["mutual-fund", "country"] "Mutual Funds"
      Paid Listed "https://finnhub.io/docs/api/mutual-fund-country-exposure"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      ]
      [AtLeastOne ["symbol", "isin"]]
      (ResultFields shapeMutualFundCountryExposure ["countryExposure"])
  MutualFundEet ->
    get "mutual-fund-eet" ["mutual-fund", "eet"] "Mutual Funds"
      Paid Listed "https://finnhub.io/docs/api/mutual-fund-eet"
      [ QueryParameter "isin" True (TextParameter False)
      ]
      []
      (ResultValue shapeMutualFundEet)
  MutualFundEetPai ->
    get "mutual-fund-eet-pai" ["mutual-fund", "eet-pai"] "Mutual Funds"
      Paid Listed "https://finnhub.io/docs/api/mutual-fund-eet-pai"
      [ QueryParameter "isin" True (TextParameter False)
      ]
      []
      (ResultValue shapeMutualFundEetPai)
  MutualFundHoldings ->
    get "mutual-fund-holdings" ["mutual-fund", "holdings"] "Mutual Funds"
      Paid Listed "https://finnhub.io/docs/api/mutual-fund-holdings"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      , QueryParameter "skip" False (IntegerParameter (Just 0))
      ]
      [AtLeastOne ["symbol", "isin"]]
      (ResultFields shapeMutualFundHoldings ["holdings"])
  MutualFundProfile ->
    get "mutual-fund-profile" ["mutual-fund", "profile"] "Mutual Funds"
      Paid Listed "https://finnhub.io/docs/api/mutual-fund-profile"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      ]
      [AtLeastOne ["symbol", "isin"]]
      (ResultFields shapeMutualFundProfile ["profile"])
  MutualFundSectorExposure ->
    get "mutual-fund-sector-exposure" ["mutual-fund", "sector"] "Mutual Funds"
      Paid Listed "https://finnhub.io/docs/api/mutual-fund-sector-exposure"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      ]
      [AtLeastOne ["symbol", "isin"]]
      (ResultFields shapeMutualFundSectorExposure ["sectorExposure"])
  CompanyCapexEstimates ->
    get "company-capex-estimates" ["stock", "capex-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-capex-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeCapexEstimates ["data"])
  CompanyDpsEstimates ->
    get "company-dps-estimates" ["stock", "dps-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-dps-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeDpsEstimates ["data"])
  CompanyEbitEstimates ->
    get "company-ebit-estimates" ["stock", "ebit-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-ebit-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeEbitEstimates ["data"])
  CompanyEbitdaEstimates ->
    get "company-ebitda-estimates" ["stock", "ebitda-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-ebitda-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeEbitdaEstimates ["data"])
  CompanyEpsEstimates ->
    get "company-eps-estimates" ["stock", "eps-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-eps-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeEarningsEstimates ["data"])
  CompanyFcfEstimates ->
    get "company-fcf-estimates" ["stock", "fcf-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-fcf-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeFcfEstimates ["data"])
  CompanyGrossIncomeEstimates ->
    get "company-gross-income-estimates" ["stock", "gross-income-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-gross-income-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeGrossIncomeEstimates ["data"])
  HistoricalPriceTarget ->
    get "historical-price-target" ["stock", "historical-price-target"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/historical-price-target"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeHistoricalPriceTarget ["data"])
  CompanyNetIncomeEstimates ->
    get "company-net-income-estimates" ["stock", "net-income-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-net-income-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeNetIncomeEstimates ["data"])
  CompanyOcfEstimates ->
    get "company-ocf-estimates" ["stock", "ocf-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-ocf-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeOcfEstimates ["data"])
  CompanyPretaxIncomeEstimates ->
    get "company-pretax-income-estimates" ["stock", "pretax-income-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-pretax-income-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapePretaxIncomeEstimates ["data"])
  PriceTarget ->
    get "price-target" ["stock", "price-target"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/price-target"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapePriceTarget ["targetHigh", "targetLow", "targetMean", "targetMedian"])
  CompanyRevenueEstimates ->
    get "company-revenue-estimates" ["stock", "revenue-estimate"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/company-revenue-estimates"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      []
      (ResultFields shapeRevenueEstimates ["data"])
  UpgradeDowngrade ->
    get "upgrade-downgrade" ["stock", "upgrade-downgrade"] "Stock Estimates"
      Paid Listed "https://finnhub.io/docs/api/upgrade-downgrade"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      ]
      []
      (ResultValue (ArrayShape shapeUpgradeDowngrade))
  IsinChange ->
    get "isin-change" ["ca", "isin-change"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/isin-change"
      [ QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeIsinChange ["data"])
  SymbolChange ->
    get "symbol-change" ["ca", "symbol-change"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/symbol-change"
      [ QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeSymbolChange ["data"])
  InstitutionalOwnership ->
    get "institutional-ownership" ["institutional", "ownership"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/institutional-ownership"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "cusip" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeInstitutionalOwnership ["data"])
  InstitutionalPortfolio ->
    get "institutional-portfolio" ["institutional", "portfolio"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/institutional-portfolio-13f"
      [ QueryParameter "cik" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeInstitutionalPortfolio ["data"])
  InstitutionalProfile ->
    get "institutional-profile" ["institutional", "profile"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/institutional-profile"
      [ QueryParameter "cik" False (TextParameter False)
      ]
      []
      (ResultFields shapeInstitutionalProfile ["data"])
  NewsSentiment ->
    get "news-sentiment" ["news-sentiment"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/news-sentiment"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeNewsSentiment ["buzz", "companyNewsScore", "sectorAverageBullishPercent", "sectorAverageNewsScore", "sentiment"])
  PressReleases ->
    get "press-releases" ["press-releases"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/press-releases"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" False DateParameter
      , QueryParameter "to" False DateParameter
      ]
      []
      (ResultFields shapePressRelease ["majorDevelopment"])
  SectorMetric ->
    get "sector-metric" ["sector", "metrics"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/sector-metrics"
      [ QueryParameter "region" True (TextParameter False)
      ]
      []
      (ResultFields shapeSectorMetric ["data"])
  StockDividends ->
    get "stock-dividends" ["stock", "dividend"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/stock-dividends"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultValue (ArrayShape shapeDividends))
  CompanyExecutive ->
    get "company-executive" ["stock", "executive"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/company-executive"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeCompanyExecutive ["executive"])
  FilingsSentiment ->
    get "filings-sentiment" ["stock", "filings-sentiment"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/filings-sentiment"
      [ QueryParameter "accessNumber" True (TextParameter False)
      ]
      []
      (ResultFields shapeSECSentimentAnalysis ["sentiment"])
  Financials ->
    get "financials" ["stock", "financials"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/financials"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "statement" True (ChoiceParameter ["bs", "ic", "cf"])
      , QueryParameter "freq" True (ChoiceParameter ["annual", "quarterly", "ttm", "ytd"])
      , QueryParameter "preliminary" False (ChoiceParameter ["true", "false"])
      ]
      [WhenChoice "freq" "ttm" "statement" ["ic", "cf"], WhenChoice "freq" "ytd" "statement" ["cf"]]
      (ResultFields shapeFinancialStatements ["financials"])
  FundOwnership ->
    get "fund-ownership" ["stock", "fund-ownership"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/fund-ownership"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "limit" False (IntegerParameter (Just 1))
      ]
      []
      (ResultFields shapeFundOwnership ["ownership"])
  HistoricalEmployeeCount ->
    get "historical-employee-count" ["stock", "historical-employee-count"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/historical-employee-count"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeHistoricalEmployeeCount ["data"])
  HistoricalMarketCap ->
    get "historical-market-cap" ["stock", "historical-market-cap"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/historical-market-cap"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultFields shapeHistoricalMarketCapData ["data"])
  Ownership ->
    get "ownership" ["stock", "ownership"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/ownership"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "limit" False (IntegerParameter (Just 1))
      ]
      []
      (ResultFields shapeOwnership ["ownership"])
  PriceMetrics ->
    get "price-metrics" ["stock", "price-metric"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/price-metrics"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultValue shapePriceMetrics)
  LegacyCompanyProfile ->
    get "company-profile" ["stock", "profile"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/company-profile"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "isin" False (TextParameter False)
      , QueryParameter "cusip" False (TextParameter False)
      ]
      [ExactlyOne ["symbol", "isin", "cusip"]]
      (ResultValue shapeCompanyProfile)
  RevenueBreakdown ->
    get "revenue-breakdown" ["stock", "revenue-breakdown"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/revenue-breakdown"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "cik" False (TextParameter False)
      ]
      [AtLeastOne ["symbol", "cik"]]
      (ResultFields shapeRevenueBreakdown ["data"])
  SimilarityIndex ->
    get "similarity-index" ["stock", "similarity-index"] "Stock Fundamentals"
      Paid Listed "https://finnhub.io/docs/api/similarity-index"
      [ QueryParameter "symbol" False (TextParameter False)
      , QueryParameter "cik" False (TextParameter False)
      , QueryParameter "freq" False (ChoiceParameter ["annual", "quarterly"])
      ]
      [AtLeastOne ["symbol", "cik"]]
      (ResultFields shapeSimilarityIndex ["similarity"])
  StockNbbo ->
    get "stock-nbbo" ["stock", "bbo"] "Stock Price"
      Paid Listed "https://finnhub.io/docs/api/stock-nbbo"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "date" True DateParameter
      , tickPageLimit
      , QueryParameter "skip" True (IntegerParameter (Just 0))
      , QueryParameter "format" False (ChoiceParameter ["json"])
      ]
      []
      (ResultAligned shapeHistoricalNBBO (CountedPage ["a", "b", "t"] ["av", "ax", "bv", "bx", "c"]))
  StockBidask ->
    get "stock-bidask" ["stock", "bidask"] "Stock Price"
      Paid Listed "https://finnhub.io/docs/api/stock-bidask"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultValue shapeLastBidAsk)
  StockCandles ->
    get "stock-candles" ["stock", "candle"] "Stock Price"
      Paid Listed "https://finnhub.io/docs/api/stock-candles"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "resolution" True (ChoiceParameter ["1", "5", "15", "30", "60", "D", "W", "M"])
      , QueryParameter "from" True (IntegerParameter (Just 0))
      , QueryParameter "to" True (IntegerParameter (Just 0))
      ]
      []
      (ResultAligned shapeStockCandles CandleSeries)
  StockBasicDividends ->
    get "stock-basic-dividends" ["stock", "dividend2"] "Stock Price"
      Paid Listed "https://finnhub.io/docs/api/stock-basic-dividends"
      [ QueryParameter "symbol" True (TextParameter False)
      ]
      []
      (ResultFields shapeDividends2 ["data"])
  StockSplits ->
    get "stock-splits" ["stock", "split"] "Stock Price"
      Paid Listed "https://finnhub.io/docs/api/stock-splits"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "from" True DateParameter
      , QueryParameter "to" True DateParameter
      ]
      []
      (ResultValue (ArrayShape shapeSplit))
  StockTick ->
    get "stock-tick" ["stock", "tick"] "Stock Price"
      Paid Listed "https://finnhub.io/docs/api/stock-tick"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "date" True DateParameter
      , tickPageLimit
      , QueryParameter "skip" True (IntegerParameter (Just 0))
      , QueryParameter "format" False (ChoiceParameter ["json"])
      ]
      []
      (ResultAligned shapeTickData (CountedPage ["p", "t"] ["v", "x", "c"]))
  TechnicalIndicator ->
    get "technical-indicator" ["indicator"] "Technical Analysis"
      Paid Listed "https://finnhub.io/docs/api/technical-indicator"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "resolution" True (ChoiceParameter ["1", "5", "15", "30", "60", "D", "W", "M"])
      , QueryParameter "from" True (IntegerParameter (Just 0))
      , QueryParameter "to" True (IntegerParameter (Just 0))
      , QueryParameter "indicator" True (TextParameter False)
      ]
      []
      (ResultStatus (ObjectShape [("s", TextShape), ("t", ArrayShape IntegerShape)]) [])
  PatternRecognition ->
    get "pattern-recognition" ["scan", "pattern"] "Technical Analysis"
      Paid Listed "https://finnhub.io/docs/api/pattern-recognition"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "resolution" True (ChoiceParameter ["1", "5", "15", "30", "60", "D", "W", "M"])
      ]
      []
      (ResultValue shapePatternRecognition)
  SupportResistance ->
    get "support-resistance" ["scan", "support-resistance"] "Technical Analysis"
      Paid Listed "https://finnhub.io/docs/api/support-resistance"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "resolution" True (ChoiceParameter ["1", "5", "15", "30", "60", "D", "W", "M"])
      ]
      []
      (ResultValue shapeSupportResistance)
  AggregateIndicator ->
    get "aggregate-indicator" ["scan", "technical-indicator"] "Technical Analysis"
      Paid Listed "https://finnhub.io/docs/api/aggregate-indicator"
      [ QueryParameter "symbol" True (TextParameter False)
      , QueryParameter "resolution" True (ChoiceParameter ["1", "5", "15", "30", "60", "D", "W", "M"])
      ]
      []
      (ResultValue shapeAggregateIndicators)

-- The three historical tick routes publish the same maximum page size.
tickPageLimit :: QueryParameter
tickPageLimit = QueryParameter "limit" True (IntegerRange 1 25000)

aiChatDefinition :: EndpointDefinition
aiChatDefinition = post "ai-chat" ["ai-chat"] "Enterprise data" "https://finnhub.io/docs/api/ai-copilot-llm"
  (ResultFields shapeAIChatResponse ["content"])

inFilingDefinition :: EndpointDefinition
inFilingDefinition = post "search-in-filing" ["global-filings", "search-in-filing"] "Global Filings Search" "https://finnhub.io/docs/api/search-in-filing"
  (ResultFields shapeInFilingResponse ["documents"])

get :: Text -> [Text] -> Text -> Access -> Lifecycle -> Text -> [QueryParameter] -> [QueryRule] -> ResultShape -> EndpointDefinition
get identifier path group tier listing source =
  EndpointDefinition (contract identifier GET path group tier listing source)

post :: Text -> [Text] -> Text -> Text -> ResultShape -> EndpointDefinition
post identifier path group source =
  EndpointDefinition (contract identifier POST path group Paid Listed source) [] []

contract :: Text -> Method -> [Text] -> Text -> Access -> Lifecycle -> Text -> Contract
contract identifier verb path group tier listing source =
  Contract identifier verb path group JSON tier listing source "2027-01-01"
    "Offline contracts and synthetic fixtures" "Unverified"

shapeAIChatResponse :: Shape
shapeAIChatResponse = ObjectShape
  [ ("chatId", TextShape)
  , ("content", TextShape)
  , ("querySummary", TextShape)
  , ("relatedQueries", ArrayShape ObjectOrTextShape)
  , ("tickers", (ArrayShape DynamicObject))
  , ("sources", (ArrayShape DynamicObject))
  , ("widgets", ArrayShape ObjectOrTextShape)
  ]

shapeAggregateIndicators :: Shape
shapeAggregateIndicators = ObjectShape
  [ ("technicalAnalysis", shapeTechnicalAnalysis)
  , ("trend", shapeTrend)
  ]

shapeAirlinePriceIndexData :: Shape
shapeAirlinePriceIndexData = ObjectShape
  [ ("data", (ArrayShape shapeAirlinePriceIndex))
  , ("airline", TextShape)
  , ("from", TextShape)
  , ("to", TextShape)
  ]

shapeAirlinePriceIndex :: Shape
shapeAirlinePriceIndex = ObjectShape
  [ ("date", TextShape)
  , ("priceIndex", NumberShape)
  , ("dailyAvgPrice", NumberShape)
  ]

shapeBankBranchRes :: Shape
shapeBankBranchRes = ObjectShape
  [ ("data", (ArrayShape shapeBankBranchData))
  , ("symbol", TextShape)
  ]

shapeBankBranchData :: Shape
shapeBankBranchData = ObjectShape
  [ ("branchId", TextShape)
  , ("address", TextShape)
  , ("state", TextShape)
  , ("zipCode", TextShape)
  , ("date", TextShape)
  ]

shapeBasicFinancials :: Shape
shapeBasicFinancials = ObjectShape
  [ ("symbol", TextShape)
  , ("metricType", TextShape)
  , ("series", shapeMetricSeriesMap)
  , ("metric", shapeMetricMap)
  ]

shapeBondCandles :: Shape
shapeBondCandles = ObjectShape
  [ ("c", (ArrayShape NumberShape))
  , ("t", (ArrayShape IntegerShape))
  , ("s", TextShape)
  ]

shapeBondProfile :: Shape
shapeBondProfile = ObjectShape
  [ ("isin", TextShape)
  , ("cusip", TextShape)
  , ("figi", TextShape)
  , ("coupon", NumberShape)
  , ("maturityDate", TextShape)
  , ("offeringPrice", NumberShape)
  , ("issueDate", TextShape)
  , ("bondType", TextShape)
  , ("debtType", TextShape)
  , ("industryGroup", TextShape)
  , ("industrySubGroup", TextShape)
  , ("asset", TextShape)
  , ("assetType", TextShape)
  , ("datedDate", TextShape)
  , ("firstCouponDate", TextShape)
  , ("originalOffering", NumberShape)
  , ("amountOutstanding", NumberShape)
  , ("paymentFrequency", TextShape)
  , ("securityLevel", TextShape)
  , ("callable", BooleanShape)
  , ("couponType", TextShape)
  ]

shapeBondTickData :: Shape
shapeBondTickData = ObjectShape
  [ ("skip", IntegerShape)
  , ("count", IntegerShape)
  , ("total", IntegerShape)
  , ("v", (ArrayShape NumberShape))
  , ("p", (ArrayShape NumberShape))
  , ("y", (ArrayShape NumberShape))
  , ("t", (ArrayShape IntegerShape))
  , ("si", (ArrayShape TextShape))
  , ("cp", (ArrayShape TextShape))
  , ("rp", (ArrayShape TextShape))
  , ("ats", (ArrayShape TextShape))
  , ("c", (ArrayShape (ArrayShape TextShape)))
  ]

shapeBondYieldCurve :: Shape
shapeBondYieldCurve = ObjectShape
  [ ("data", (ArrayShape shapeBondYieldCurveInfo))
  , ("code", TextShape)
  ]

shapeBondYieldCurveInfo :: Shape
shapeBondYieldCurveInfo = ObjectShape
  [ ("d", TextShape)
  , ("v", NumberShape)
  ]

shapeCapexEstimates :: Shape
shapeCapexEstimates = ObjectShape
  [ ("data", (ArrayShape shapeCapexEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeCapexEstimatesInfo :: Shape
shapeCapexEstimatesInfo = ObjectShape
  [ ("capexAvg", NumberShape)
  , ("capexHigh", NumberShape)
  , ("capexLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeCompanyESG :: Shape
shapeCompanyESG = ObjectShape
  [ ("symbol", TextShape)
  , ("totalESGScore", NumberShape)
  , ("environmentScore", NumberShape)
  , ("governanceScore", NumberShape)
  , ("socialScore", NumberShape)
  , ("data", shapeCompanyESGMap)
  ]

shapeCompanyESGMap :: Shape
shapeCompanyESGMap = DynamicObject

shapeCompanyEarningsQualityScore :: Shape
shapeCompanyEarningsQualityScore = ObjectShape
  [ ("symbol", TextShape)
  , ("freq", TextShape)
  , ("data", (ArrayShape shapeCompanyEarningsQualityScoreData))
  ]

shapeCompanyEarningsQualityScoreData :: Shape
shapeCompanyEarningsQualityScoreData = ObjectShape
  [ ("period", TextShape)
  , ("growth", NumberShape)
  , ("profitability", NumberShape)
  , ("cashGenerationCapitalAllocation", NumberShape)
  , ("leverage", NumberShape)
  , ("score", NumberShape)
  , ("letterScore", TextShape)
  ]

shapeCompanyExecutive :: Shape
shapeCompanyExecutive = ObjectShape
  [ ("symbol", TextShape)
  , ("executive", (ArrayShape shapeCompany))
  ]

shapeCompany :: Shape
shapeCompany = ObjectShape
  [ ("name", TextShape)
  , ("age", IntegerShape)
  , ("title", TextShape)
  , ("since", TextShape)
  , ("sex", TextShape)
  , ("compensation", IntegerShape)
  , ("currency", TextShape)
  ]

shapeCompanyNews :: Shape
shapeCompanyNews = ObjectShape
  [ ("category", TextShape)
  , ("datetime", IntegerShape)
  , ("headline", TextShape)
  , ("id", IntegerShape)
  , ("image", TextShape)
  , ("related", TextShape)
  , ("source", TextShape)
  , ("summary", TextShape)
  , ("url", TextShape)
  ]

shapeCompanyProfile :: Shape
shapeCompanyProfile = ObjectShape
  [ ("alias", (ArrayShape TextShape))
  , ("address", TextShape)
  , ("city", TextShape)
  , ("country", TextShape)
  , ("currency", TextShape)
  , ("estimateCurrency", TextShape)
  , ("marketCapCurrency", TextShape)
  , ("cusip", TextShape)
  , ("sedol", TextShape)
  , ("description", TextShape)
  , ("exchange", TextShape)
  , ("isin", TextShape)
  , ("lei", TextShape)
  , ("irUrl", TextShape)
  , ("naicsNationalIndustry", TextShape)
  , ("naics", TextShape)
  , ("naicsSector", TextShape)
  , ("naicsSubsector", TextShape)
  , ("name", TextShape)
  , ("phone", TextShape)
  , ("state", TextShape)
  , ("ticker", TextShape)
  , ("weburl", TextShape)
  , ("ipo", TextShape)
  , ("marketCapitalization", NumberShape)
  , ("shareOutstanding", NumberShape)
  , ("employeeTotal", NumberOrTextShape)
  , ("logo", TextShape)
  , ("finnhubIndustry", TextShape)
  ]

shapeCongressionalTrading :: Shape
shapeCongressionalTrading = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeCongressionalTransaction))
  ]

shapeCongressionalTransaction :: Shape
shapeCongressionalTransaction = ObjectShape
  [ ("amountFrom", NumberShape)
  , ("amountTo", NumberShape)
  , ("assetName", TextShape)
  , ("filingDate", TextShape)
  , ("name", TextShape)
  , ("ownerType", TextShape)
  , ("position", TextShape)
  , ("symbol", TextShape)
  , ("transactionDate", TextShape)
  , ("transactionType", TextShape)
  ]

shapeCountryMetadata :: Shape
shapeCountryMetadata = ObjectShape
  [ ("country", TextShape)
  , ("code2", TextShape)
  , ("code3", TextShape)
  , ("codeNo", TextShape)
  , ("currency", TextShape)
  , ("currencyCode", TextShape)
  , ("region", TextShape)
  , ("subRegion", TextShape)
  , ("rating", TextShape)
  , ("defaultSpread", NumberShape)
  , ("countryRiskPremium", NumberShape)
  , ("equityRiskPremium", NumberShape)
  , ("logo", TextShape)
  ]

shapeCovidInfo :: Shape
shapeCovidInfo = ObjectShape
  [ ("state", TextShape)
  , ("case", NumberShape)
  , ("death", NumberShape)
  , ("updated", TextShape)
  ]

shapeCryptoCandles :: Shape
shapeCryptoCandles = ObjectShape
  [ ("o", (ArrayShape NumberShape))
  , ("h", (ArrayShape NumberShape))
  , ("l", (ArrayShape NumberShape))
  , ("c", (ArrayShape NumberShape))
  , ("v", (ArrayShape NumberShape))
  , ("t", (ArrayShape IntegerShape))
  , ("s", TextShape)
  ]

shapeCryptoProfile :: Shape
shapeCryptoProfile = ObjectShape
  [ ("longName", TextShape)
  , ("name", TextShape)
  , ("description", TextShape)
  , ("website", TextShape)
  , ("marketCap", NumberShape)
  , ("totalSupply", NumberShape)
  , ("maxSupply", NumberShape)
  , ("circulatingSupply", NumberShape)
  , ("logo", TextShape)
  , ("launchDate", TextShape)
  , ("proofType", TextShape)
  ]

shapeCryptoSymbol :: Shape
shapeCryptoSymbol = ObjectShape
  [ ("description", TextShape)
  , ("displaySymbol", TextShape)
  , ("symbol", TextShape)
  ]

shapeDividends :: Shape
shapeDividends = ObjectShape
  [ ("symbol", TextShape)
  , ("date", TextShape)
  , ("amount", NumberShape)
  , ("adjustedAmount", NumberShape)
  , ("payDate", TextShape)
  , ("recordDate", TextShape)
  , ("declarationDate", TextShape)
  , ("currency", TextShape)
  , ("freq", TextShape)
  ]

shapeDividends2 :: Shape
shapeDividends2 = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeDividends2Info))
  ]

shapeDividends2Info :: Shape
shapeDividends2Info = ObjectShape
  [ ("exDate", TextShape)
  , ("amount", NumberShape)
  ]

shapeDpsEstimates :: Shape
shapeDpsEstimates = ObjectShape
  [ ("data", (ArrayShape shapeDpsEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeDpsEstimatesInfo :: Shape
shapeDpsEstimatesInfo = ObjectShape
  [ ("dpsAvg", NumberShape)
  , ("dpsHigh", NumberShape)
  , ("dpsLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeETFsAllocation :: Shape
shapeETFsAllocation = ObjectShape
  [ ("symbol", TextShape)
  , ("data", shapeETFAllocationData)
  ]

shapeETFAllocationData :: Shape
shapeETFAllocationData = ObjectShape
  [ ("largeBlend", NumberShape)
  , ("largeGrowth", NumberShape)
  , ("largeValue", NumberShape)
  , ("midBlend", NumberShape)
  , ("midGrowth", NumberShape)
  , ("midValue", NumberShape)
  , ("smallBlend", NumberShape)
  , ("smallGrowth", NumberShape)
  , ("smallValue", NumberShape)
  ]

shapeETFsCountryExposure :: Shape
shapeETFsCountryExposure = ObjectShape
  [ ("symbol", TextShape)
  , ("countryExposure", (ArrayShape shapeETFCountryExposureData))
  ]

shapeETFCountryExposureData :: Shape
shapeETFCountryExposureData = ObjectShape
  [ ("country", TextShape)
  , ("exposure", NumberShape)
  ]

shapeETFsHoldings :: Shape
shapeETFsHoldings = ObjectShape
  [ ("symbol", TextShape)
  , ("atDate", TextShape)
  , ("numberOfHoldings", IntegerShape)
  , ("holdings", (ArrayShape shapeETFHoldingsData))
  ]

shapeETFHoldingsData :: Shape
shapeETFHoldingsData = ObjectShape
  [ ("symbol", TextShape)
  , ("name", TextShape)
  , ("isin", TextShape)
  , ("cusip", TextShape)
  , ("share", NumberShape)
  , ("percent", NumberShape)
  , ("value", NumberShape)
  , ("assetType", TextShape)
  ]

shapeETFsProfile :: Shape
shapeETFsProfile = ObjectShape
  [ ("symbol", TextShape)
  , ("profile", shapeETFProfileData)
  ]

shapeETFProfileData :: Shape
shapeETFProfileData = ObjectShape
  [ ("name", TextShape)
  , ("assetClass", TextShape)
  , ("investmentSegment", TextShape)
  , ("aum", NumberShape)
  , ("nav", NumberShape)
  , ("navCurrency", TextShape)
  , ("expenseRatio", NumberShape)
  , ("trackingIndex", TextShape)
  , ("etfCompany", TextShape)
  , ("domicile", TextShape)
  , ("inceptionDate", TextShape)
  , ("website", TextShape)
  , ("logo", TextShape)
  , ("isin", TextShape)
  , ("cusip", TextShape)
  , ("priceToEarnings", NumberShape)
  , ("priceToBook", NumberShape)
  , ("avgVolume", NumberShape)
  , ("description", TextShape)
  , ("isInverse", BooleanShape)
  , ("isLeveraged", BooleanShape)
  , ("leverageFactor", NumberShape)
  , ("dividendYield", NumberShape)
  ]

shapeETFsSectorExposure :: Shape
shapeETFsSectorExposure = ObjectShape
  [ ("symbol", TextShape)
  , ("sectorExposure", (ArrayShape shapeETFSectorExposureData))
  ]

shapeETFSectorExposureData :: Shape
shapeETFSectorExposureData = ObjectShape
  [ ("industry", TextShape)
  , ("exposure", NumberShape)
  ]

shapeEarningResult :: Shape
shapeEarningResult = ObjectShape
  [ ("actual", NumberShape)
  , ("estimate", NumberShape)
  , ("surprise", NumberShape)
  , ("surprisePercent", NumberShape)
  , ("period", TextShape)
  , ("symbol", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeEarningsCalendar :: Shape
shapeEarningsCalendar = ObjectShape
  [ ("earningsCalendar", (ArrayShape shapeEarningRelease))
  ]

shapeEarningRelease :: Shape
shapeEarningRelease = ObjectShape
  [ ("symbol", TextShape)
  , ("date", TextShape)
  , ("hour", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  , ("epsEstimate", NumberShape)
  , ("epsActual", NumberShape)
  , ("revenueEstimate", NumberShape)
  , ("revenueActual", NumberShape)
  ]

shapeEarningsCallLive :: Shape
shapeEarningsCallLive = ObjectShape
  [ ("event", (ArrayShape shapeEarningsCallLiveResult))
  ]

shapeEarningsCallLiveResult :: Shape
shapeEarningsCallLiveResult = ObjectShape
  [ ("symbol", TextShape)
  , ("event", TextShape)
  , ("time", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  , ("liveAudio", TextShape)
  , ("recording", TextShape)
  ]

shapeEarningsCallTranscripts :: Shape
shapeEarningsCallTranscripts = ObjectShape
  [ ("symbol", TextShape)
  , ("transcript", (ArrayShape shapeTranscriptContent))
  , ("participant", (ArrayShape shapeTranscriptParticipant))
  , ("audio", TextShape)
  , ("id", TextShape)
  , ("title", TextShape)
  , ("time", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeEarningsCallTranscriptsList :: Shape
shapeEarningsCallTranscriptsList = ObjectShape
  [ ("symbol", TextShape)
  , ("transcripts", (ArrayShape shapeStockTranscripts))
  ]

shapeEarningsEstimates :: Shape
shapeEarningsEstimates = ObjectShape
  [ ("data", (ArrayShape shapeEarningsEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeEarningsEstimatesInfo :: Shape
shapeEarningsEstimatesInfo = ObjectShape
  [ ("epsAvg", NumberShape)
  , ("epsHigh", NumberShape)
  , ("epsLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeEbitEstimates :: Shape
shapeEbitEstimates = ObjectShape
  [ ("data", (ArrayShape shapeEbitEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeEbitEstimatesInfo :: Shape
shapeEbitEstimatesInfo = ObjectShape
  [ ("ebitAvg", NumberShape)
  , ("ebitHigh", NumberShape)
  , ("ebitLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeEbitdaEstimates :: Shape
shapeEbitdaEstimates = ObjectShape
  [ ("data", (ArrayShape shapeEbitdaEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeEbitdaEstimatesInfo :: Shape
shapeEbitdaEstimatesInfo = ObjectShape
  [ ("ebitdaAvg", NumberShape)
  , ("ebitdaHigh", NumberShape)
  , ("ebitdaLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeEconomicCalendar :: Shape
shapeEconomicCalendar = ObjectShape
  [ ("economicCalendar", (ArrayShape shapeEconomicEvent))
  ]

shapeEconomicEvent :: Shape
shapeEconomicEvent = ObjectShape
  [ ("actual", NumberShape)
  , ("prev", NumberShape)
  , ("country", TextShape)
  , ("unit", TextShape)
  , ("estimate", NumberShape)
  , ("event", TextShape)
  , ("impact", TextShape)
  , ("time", TextShape)
  ]

shapeEconomicCode :: Shape
shapeEconomicCode = ObjectShape
  [ ("code", TextShape)
  , ("country", TextShape)
  , ("name", TextShape)
  , ("unit", TextShape)
  ]

shapeEconomicData :: Shape
shapeEconomicData = ObjectShape
  [ ("data", (ArrayShape shapeEconomicDataInfo))
  , ("code", TextShape)
  ]

shapeEconomicDataInfo :: Shape
shapeEconomicDataInfo = ObjectShape
  [ ("date", TextShape)
  , ("value", NumberShape)
  ]

shapeFDAComitteeMeeting :: Shape
shapeFDAComitteeMeeting = ObjectShape
  [ ("fromDate", TextShape)
  , ("toDate", TextShape)
  , ("eventDescription", TextShape)
  , ("url", TextShape)
  ]

shapeFcfEstimates :: Shape
shapeFcfEstimates = ObjectShape
  [ ("data", (ArrayShape shapeFcfEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeFcfEstimatesInfo :: Shape
shapeFcfEstimatesInfo = ObjectShape
  [ ("fcfAvg", NumberShape)
  , ("fcfHigh", NumberShape)
  , ("fcfLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeFiling :: Shape
shapeFiling = ObjectShape
  [ ("accessNumber", TextShape)
  , ("symbol", TextShape)
  , ("cik", TextShape)
  , ("form", TextShape)
  , ("filedDate", TextShape)
  , ("acceptedDate", TextShape)
  , ("reportUrl", TextShape)
  , ("filingUrl", TextShape)
  ]

shapeFinancialStatements :: Shape
shapeFinancialStatements = ObjectShape
  [ ("symbol", TextShape)
  , ("financials", (ArrayShape shapeFinancialMap))
  ]

shapeFinancialMap :: Shape
shapeFinancialMap = DynamicObject

shapeFinancialsAsReported :: Shape
shapeFinancialsAsReported = ObjectShape
  [ ("symbol", TextShape)
  , ("cik", TextShape)
  , ("data", (ArrayShape shapeReport))
  ]

shapeForexCandles :: Shape
shapeForexCandles = ObjectShape
  [ ("o", (ArrayShape NumberShape))
  , ("h", (ArrayShape NumberShape))
  , ("l", (ArrayShape NumberShape))
  , ("c", (ArrayShape NumberShape))
  , ("v", (ArrayShape NumberShape))
  , ("t", (ArrayShape NumberShape))
  , ("s", TextShape)
  ]

shapeForexSymbol :: Shape
shapeForexSymbol = ObjectShape
  [ ("description", TextShape)
  , ("displaySymbol", TextShape)
  , ("symbol", TextShape)
  ]

shapeForexrates :: Shape
shapeForexrates = ObjectShape
  [ ("base", TextShape)
  , ("quote", shapeForexRate)
  ]

shapeForexRate :: Shape
shapeForexRate = DynamicObject

shapeFundOwnership :: Shape
shapeFundOwnership = ObjectShape
  [ ("symbol", TextShape)
  , ("ownership", (ArrayShape shapeFundOwnershipInfo))
  ]

shapeFundOwnershipInfo :: Shape
shapeFundOwnershipInfo = ObjectShape
  [ ("name", TextShape)
  , ("share", IntegerShape)
  , ("change", IntegerShape)
  , ("filingDate", TextShape)
  , ("portfolioPercent", NumberShape)
  ]

shapeGrossIncomeEstimates :: Shape
shapeGrossIncomeEstimates = ObjectShape
  [ ("data", (ArrayShape shapeGrossIncomeEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeGrossIncomeEstimatesInfo :: Shape
shapeGrossIncomeEstimatesInfo = ObjectShape
  [ ("grossIncomeAvg", NumberShape)
  , ("grossIncomeHigh", NumberShape)
  , ("grossIncomeLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeHistoricalCompanyESG :: Shape
shapeHistoricalCompanyESG = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeCompanyESG2))
  ]

shapeCompanyESG2 :: Shape
shapeCompanyESG2 = ObjectShape
  [ ("totalESGScore", NumberShape)
  , ("environmentScore", NumberShape)
  , ("governanceScore", NumberShape)
  , ("socialScore", NumberShape)
  , ("data", shapeCompanyESGMap)
  , ("period", TextShape)
  ]

shapeHistoricalEmployeeCount :: Shape
shapeHistoricalEmployeeCount = ObjectShape
  [ ("data", (ArrayShape shapeEmployeeCount))
  , ("symbol", TextShape)
  ]

shapeEmployeeCount :: Shape
shapeEmployeeCount = ObjectShape
  [ ("atDate", TextShape)
  , ("employee", NumberShape)
  ]

shapeHistoricalMarketCapData :: Shape
shapeHistoricalMarketCapData = ObjectShape
  [ ("data", (ArrayShape shapeMarketCapData))
  , ("symbol", TextShape)
  , ("currency", TextShape)
  ]

shapeHistoricalNBBO :: Shape
shapeHistoricalNBBO = ObjectShape
  [ ("s", TextShape)
  , ("skip", IntegerShape)
  , ("count", IntegerShape)
  , ("total", IntegerShape)
  , ("av", (ArrayShape NumberShape))
  , ("a", (ArrayShape NumberShape))
  , ("ax", (ArrayShape TextShape))
  , ("bv", (ArrayShape NumberShape))
  , ("b", (ArrayShape NumberShape))
  , ("bx", (ArrayShape TextShape))
  , ("t", (ArrayShape IntegerShape))
  , ("c", (ArrayShape (ArrayShape TextShape)))
  ]

shapeHistoricalPriceTarget :: Shape
shapeHistoricalPriceTarget = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapePriceTarget))
  ]

shapeIPOCalendar :: Shape
shapeIPOCalendar = ObjectShape
  [ ("ipoCalendar", (ArrayShape shapeIPOEvent))
  ]

shapeIPOEvent :: Shape
shapeIPOEvent = ObjectShape
  [ ("symbol", TextShape)
  , ("date", TextShape)
  , ("exchange", TextShape)
  , ("name", TextShape)
  , ("status", TextShape)
  , ("price", TextShape)
  , ("numberOfShares", NumberShape)
  , ("totalSharesValue", NumberShape)
  ]

shapeInFilingResponse :: Shape
shapeInFilingResponse = ObjectShape
  [ ("filingId", TextShape)
  , ("title", TextShape)
  , ("filerId", TextShape)
  , ("symbol", UnspecifiedShape)
  , ("name", TextShape)
  , ("acceptanceDate", TextShape)
  , ("filedDate", TextShape)
  , ("reportDate", TextShape)
  , ("form", TextShape)
  , ("amend", BooleanShape)
  , ("source", TextShape)
  , ("pageCount", IntegerShape)
  , ("documentCount", IntegerShape)
  , ("documents", (ArrayShape shapeDocumentResponse))
  ]

shapeDocumentResponse :: Shape
shapeDocumentResponse = ObjectShape
  [ ("documentId", TextShape)
  , ("title", TextShape)
  , ("hits", TextShape)
  , ("url", TextShape)
  , ("format", TextShape)
  , ("excerpts", (ArrayShape shapeExcerptResponse))
  ]

shapeExcerptResponse :: Shape
shapeExcerptResponse = ObjectShape
  [ ("content", TextShape)
  , ("snippetId", TextShape)
  , ("startOffset", TextShape)
  , ("endOffset", TextShape)
  ]

shapeIndicesConstituents :: Shape
shapeIndicesConstituents = ObjectShape
  [ ("symbol", TextShape)
  , ("constituents", (ArrayShape TextShape))
  , ("constituentsBreakdown", (ArrayShape shapeIndicesConstituentsBreakdown))
  ]

shapeIndicesConstituentsBreakdown :: Shape
shapeIndicesConstituentsBreakdown = ObjectShape
  [ ("symbol", TextShape)
  , ("name", TextShape)
  , ("isin", TextShape)
  , ("cusip", TextShape)
  , ("shareClassFIGI", TextShape)
  , ("weight", NumberShape)
  ]

shapeInsiderSentiments :: Shape
shapeInsiderSentiments = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeInsiderSentimentsData))
  ]

shapeInsiderSentimentsData :: Shape
shapeInsiderSentimentsData = ObjectShape
  [ ("symbol", TextShape)
  , ("year", IntegerShape)
  , ("month", IntegerShape)
  , ("change", IntegerShape)
  , ("mspr", NumberShape)
  ]

shapeInsiderTransactions :: Shape
shapeInsiderTransactions = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeTransactions))
  ]

shapeInstitutionalOwnership :: Shape
shapeInstitutionalOwnership = ObjectShape
  [ ("symbol", TextShape)
  , ("cusip", TextShape)
  , ("data", (ArrayShape shapeInstitutionalOwnershipGroup))
  ]

shapeInstitutionalOwnershipGroup :: Shape
shapeInstitutionalOwnershipGroup = ObjectShape
  [ ("reportDate", TextShape)
  , ("ownership", (ArrayShape shapeInstitutionalOwnershipInfo))
  ]

shapeInstitutionalOwnershipInfo :: Shape
shapeInstitutionalOwnershipInfo = ObjectShape
  [ ("cik", TextShape)
  , ("name", TextShape)
  , ("putCall", TextShape)
  , ("change", NumberShape)
  , ("noVoting", NumberShape)
  , ("percentage", NumberShape)
  , ("share", NumberShape)
  , ("sharedVoting", NumberShape)
  , ("soleVoting", NumberShape)
  , ("value", NumberShape)
  ]

shapeInstitutionalPortfolio :: Shape
shapeInstitutionalPortfolio = ObjectShape
  [ ("name", TextShape)
  , ("cik", TextShape)
  , ("data", (ArrayShape shapeInstitutionalPortfolioGroup))
  ]

shapeInstitutionalPortfolioGroup :: Shape
shapeInstitutionalPortfolioGroup = ObjectShape
  [ ("reportDate", TextShape)
  , ("filingDate", TextShape)
  , ("portfolio", (ArrayShape shapeInstitutionalPortfolioInfo))
  ]

shapeInstitutionalPortfolioInfo :: Shape
shapeInstitutionalPortfolioInfo = ObjectShape
  [ ("symbol", TextShape)
  , ("cusip", TextShape)
  , ("name", TextShape)
  , ("putCall", TextShape)
  , ("change", NumberShape)
  , ("noVoting", NumberShape)
  , ("percentage", NumberShape)
  , ("share", NumberShape)
  , ("sharedVoting", NumberShape)
  , ("soleVoting", NumberShape)
  , ("value", NumberShape)
  ]

shapeInstitutionalProfile :: Shape
shapeInstitutionalProfile = ObjectShape
  [ ("cik", TextShape)
  , ("data", (ArrayShape shapeInstitutionalProfileInfo))
  ]

shapeInstitutionalProfileInfo :: Shape
shapeInstitutionalProfileInfo = ObjectShape
  [ ("cik", TextShape)
  , ("firmType", TextShape)
  , ("manager", TextShape)
  , ("philosophy", TextShape)
  , ("profile", TextShape)
  , ("profileImg", TextShape)
  ]

shapeInternationalFiling :: Shape
shapeInternationalFiling = ObjectShape
  [ ("symbol", TextShape)
  , ("companyName", TextShape)
  , ("filedDate", TextShape)
  , ("category", TextShape)
  , ("title", TextShape)
  , ("description", TextShape)
  , ("url", TextShape)
  , ("language", TextShape)
  , ("country", TextShape)
  ]

shapeInvestmentThemes :: Shape
shapeInvestmentThemes = ObjectShape
  [ ("theme", TextShape)
  , ("data", (ArrayShape shapeInvestmentThemePortfolio))
  ]

shapeInvestmentThemePortfolio :: Shape
shapeInvestmentThemePortfolio = ObjectShape
  [ ("symbol", TextShape)
  ]

shapeIsinChange :: Shape
shapeIsinChange = ObjectShape
  [ ("fromDate", TextShape)
  , ("toDate", TextShape)
  , ("data", (ArrayShape shapeIsinChangeInfo))
  ]

shapeIsinChangeInfo :: Shape
shapeIsinChangeInfo = ObjectShape
  [ ("atDate", TextShape)
  , ("oldIsin", TextShape)
  , ("newIsin", TextShape)
  ]

shapeLastBidAsk :: Shape
shapeLastBidAsk = ObjectShape
  [ ("b", NumberShape)
  , ("a", NumberShape)
  , ("bv", NumberShape)
  , ("av", NumberShape)
  , ("t", IntegerShape)
  ]

shapeLobbyingResult :: Shape
shapeLobbyingResult = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeLobbyingData))
  ]

shapeLobbyingData :: Shape
shapeLobbyingData = ObjectShape
  [ ("symbol", TextShape)
  , ("name", TextShape)
  , ("description", TextShape)
  , ("country", TextShape)
  , ("year", IntegerShape)
  , ("period", TextShape)
  , ("income", NumberShape)
  , ("expenses", NumberShape)
  , ("documentUrl", TextShape)
  , ("postedName", TextShape)
  , ("date", TextShape)
  , ("clientId", TextShape)
  , ("registrantId", TextShape)
  , ("senateId", TextShape)
  , ("houseregistrantId", TextShape)
  ]

shapeMarketCapData :: Shape
shapeMarketCapData = ObjectShape
  [ ("atDate", TextShape)
  , ("marketCapitalization", NumberShape)
  ]

shapeMarketHoliday :: Shape
shapeMarketHoliday = ObjectShape
  [ ("timezone", TextShape)
  , ("exchange", TextShape)
  , ("data", (ArrayShape shapeMarketHolidayData))
  ]

shapeMarketHolidayData :: Shape
shapeMarketHolidayData = ObjectShape
  [ ("eventName", TextShape)
  , ("atDate", TextShape)
  , ("tradingHour", TextShape)
  ]

shapeMarketNews :: Shape
shapeMarketNews = ObjectShape
  [ ("category", TextShape)
  , ("datetime", IntegerShape)
  , ("headline", TextShape)
  , ("id", IntegerShape)
  , ("image", TextShape)
  , ("related", TextShape)
  , ("source", TextShape)
  , ("summary", TextShape)
  , ("url", TextShape)
  ]

shapeMarketStatus :: Shape
shapeMarketStatus = ObjectShape
  [ ("exchange", TextShape)
  , ("timezone", TextShape)
  , ("session", TextShape)
  , ("holiday", TextShape)
  , ("isOpen", BooleanShape)
  , ("t", IntegerShape)
  ]

shapeMetricMap :: Shape
shapeMetricMap = DynamicObject

shapeMetricSeriesMap :: Shape
shapeMetricSeriesMap = DynamicObject

shapeMutualFundCountryExposure :: Shape
shapeMutualFundCountryExposure = ObjectShape
  [ ("symbol", TextShape)
  , ("countryExposure", (ArrayShape shapeMutualFundCountryExposureData))
  ]

shapeMutualFundCountryExposureData :: Shape
shapeMutualFundCountryExposureData = ObjectShape
  [ ("country", TextShape)
  , ("exposure", NumberShape)
  ]

shapeMutualFundEet :: Shape
shapeMutualFundEet = ObjectShape
  [ ("isin", TextShape)
  , ("data", shapeMutualFundEetData)
  ]

shapeMutualFundEetData :: Shape
shapeMutualFundEetData = DynamicObject

shapeMutualFundEetPai :: Shape
shapeMutualFundEetPai = ObjectShape
  [ ("isin", TextShape)
  , ("data", shapeMutualFundEetPaiData)
  ]

shapeMutualFundEetPaiData :: Shape
shapeMutualFundEetPaiData = DynamicObject

shapeMutualFundHoldings :: Shape
shapeMutualFundHoldings = ObjectShape
  [ ("symbol", TextShape)
  , ("atDate", TextShape)
  , ("numberOfHoldings", IntegerShape)
  , ("holdings", (ArrayShape shapeMutualFundHoldingsData))
  ]

shapeMutualFundHoldingsData :: Shape
shapeMutualFundHoldingsData = ObjectShape
  [ ("symbol", TextShape)
  , ("name", TextShape)
  , ("isin", TextShape)
  , ("cusip", TextShape)
  , ("share", NumberShape)
  , ("percent", NumberShape)
  , ("value", NumberShape)
  , ("assetType", TextShape)
  ]

shapeMutualFundProfile :: Shape
shapeMutualFundProfile = ObjectShape
  [ ("symbol", TextShape)
  , ("profile", shapeMutualFundProfileData)
  ]

shapeMutualFundProfileData :: Shape
shapeMutualFundProfileData = ObjectShape
  [ ("name", TextShape)
  , ("category", TextShape)
  , ("investmentSegment", TextShape)
  , ("totalNav", NumberShape)
  , ("expenseRatio", NumberShape)
  , ("benchmark", TextShape)
  , ("inceptionDate", TextShape)
  , ("description", TextShape)
  , ("fundFamily", TextShape)
  , ("fundCompany", TextShape)
  , ("manager", TextShape)
  , ("status", TextShape)
  , ("beta", NumberShape)
  , ("deferredLoad", NumberShape)
  , ("fee12b1", NumberShape)
  , ("frontLoad", NumberShape)
  , ("iraMinInvestment", NumberShape)
  , ("isin", TextShape)
  , ("cusip", TextShape)
  , ("maxRedemptionFee", NumberShape)
  , ("standardMinInvestment", NumberShape)
  , ("turnover", NumberShape)
  , ("seriesId", TextShape)
  , ("seriesName", TextShape)
  , ("classId", TextShape)
  , ("className", TextShape)
  , ("sfdrClassification", TextShape)
  , ("currency", TextShape)
  ]

shapeMutualFundSectorExposure :: Shape
shapeMutualFundSectorExposure = ObjectShape
  [ ("symbol", TextShape)
  , ("sectorExposure", (ArrayShape shapeMutualFundSectorExposureData))
  ]

shapeMutualFundSectorExposureData :: Shape
shapeMutualFundSectorExposureData = ObjectShape
  [ ("sector", TextShape)
  , ("exposure", NumberShape)
  ]

shapeNetIncomeEstimates :: Shape
shapeNetIncomeEstimates = ObjectShape
  [ ("data", (ArrayShape shapeNetIncomeEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeNetIncomeEstimatesInfo :: Shape
shapeNetIncomeEstimatesInfo = ObjectShape
  [ ("netIncomeAvg", NumberShape)
  , ("netIncomeHigh", NumberShape)
  , ("netIncomeLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeNewsSentiment :: Shape
shapeNewsSentiment = ObjectShape
  [ ("buzz", shapeCompanyNewsStatistics)
  , ("companyNewsScore", NumberShape)
  , ("sectorAverageBullishPercent", NumberShape)
  , ("sectorAverageNewsScore", NumberShape)
  , ("sentiment", shapeSentiment)
  , ("symbol", TextShape)
  ]

shapeCompanyNewsStatistics :: Shape
shapeCompanyNewsStatistics = ObjectShape
  [ ("articlesInLastWeek", IntegerShape)
  , ("buzz", NumberShape)
  , ("weeklyAverage", NumberShape)
  ]

shapeNewsroom :: Shape
shapeNewsroom = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeNewsroomArticle))
  ]

shapeNewsroomArticle :: Shape
shapeNewsroomArticle = ObjectShape
  [ ("atDate", TextShape)
  , ("title", TextShape)
  , ("fullText", TextShape)
  , ("url", TextShape)
  ]

shapeOcfEstimates :: Shape
shapeOcfEstimates = ObjectShape
  [ ("data", (ArrayShape shapeOcfEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeOcfEstimatesInfo :: Shape
shapeOcfEstimatesInfo = ObjectShape
  [ ("ocfAvg", NumberShape)
  , ("ocfHigh", NumberShape)
  , ("ocfLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeOwnership :: Shape
shapeOwnership = ObjectShape
  [ ("symbol", TextShape)
  , ("ownership", (ArrayShape shapeOwnershipInfo))
  ]

shapeOwnershipInfo :: Shape
shapeOwnershipInfo = ObjectShape
  [ ("name", TextShape)
  , ("share", IntegerShape)
  , ("change", IntegerShape)
  , ("filingDate", TextShape)
  ]

shapePatternRecognition :: Shape
shapePatternRecognition = ObjectShape
  [ ("points", (ArrayShape shapeScanPattern))
  ]

shapePressRelease :: Shape
shapePressRelease = ObjectShape
  [ ("symbol", TextShape)
  , ("majorDevelopment", (ArrayShape shapeDevelopment))
  ]

shapeDevelopment :: Shape
shapeDevelopment = ObjectShape
  [ ("symbol", TextShape)
  , ("datetime", TextShape)
  , ("headline", TextShape)
  , ("description", TextShape)
  , ("url", TextShape)
  ]

shapePretaxIncomeEstimates :: Shape
shapePretaxIncomeEstimates = ObjectShape
  [ ("data", (ArrayShape shapePretaxIncomeEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapePretaxIncomeEstimatesInfo :: Shape
shapePretaxIncomeEstimatesInfo = ObjectShape
  [ ("pretaxIncomeAvg", NumberShape)
  , ("pretaxIncomeHigh", NumberShape)
  , ("pretaxIncomeLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapePriceMetrics :: Shape
shapePriceMetrics = ObjectShape
  [ ("symbol", TextShape)
  , ("atDate", TextShape)
  , ("data", shapePriceMetricMap)
  ]

shapePriceMetricMap :: Shape
shapePriceMetricMap = DynamicObject

shapePriceTarget :: Shape
shapePriceTarget = ObjectShape
  [ ("symbol", TextShape)
  , ("targetHigh", NumberShape)
  , ("targetLow", NumberShape)
  , ("targetMean", NumberShape)
  , ("targetMedian", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("lastUpdated", TextShape)
  ]

shapeRecommendationTrend :: Shape
shapeRecommendationTrend = ObjectShape
  [ ("symbol", TextShape)
  , ("buy", IntegerShape)
  , ("hold", IntegerShape)
  , ("period", TextShape)
  , ("sell", IntegerShape)
  , ("strongBuy", IntegerShape)
  , ("strongSell", IntegerShape)
  ]

shapeReport :: Shape
shapeReport = ObjectShape
  [ ("accessNumber", TextShape)
  , ("symbol", TextShape)
  , ("cik", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  , ("form", TextShape)
  , ("startDate", TextShape)
  , ("endDate", TextShape)
  , ("filedDate", TextShape)
  , ("acceptedDate", TextShape)
  , ("report", shapeReportDataMap)
  ]

shapeReportDataMap :: Shape
shapeReportDataMap = DynamicObject

shapeRevenueBreakdown :: Shape
shapeRevenueBreakdown = ObjectShape
  [ ("symbol", TextShape)
  , ("cik", TextShape)
  , ("data", (ArrayShape shapeBreakdownItem))
  ]

shapeBreakdownItem :: Shape
shapeBreakdownItem = ObjectShape
  [ ("accessNumber", TextShape)
  , ("breakdown", shapeBreakdownItemMap)
  ]

shapeBreakdownItemMap :: Shape
shapeBreakdownItemMap = DynamicObject

shapeRevenueBreakdown2 :: Shape
shapeRevenueBreakdown2 = ObjectShape
  [ ("symbol", TextShape)
  , ("currency", TextShape)
  , ("data", DynamicObject)
  ]

shapeRevenueEstimates :: Shape
shapeRevenueEstimates = ObjectShape
  [ ("data", (ArrayShape shapeRevenueEstimatesInfo))
  , ("freq", TextShape)
  , ("symbol", TextShape)
  ]

shapeRevenueEstimatesInfo :: Shape
shapeRevenueEstimatesInfo = ObjectShape
  [ ("revenueAvg", NumberShape)
  , ("revenueHigh", NumberShape)
  , ("revenueLow", NumberShape)
  , ("numberAnalysts", IntegerShape)
  , ("period", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeSECSentimentAnalysis :: Shape
shapeSECSentimentAnalysis = ObjectShape
  [ ("accessNumber", TextShape)
  , ("symbol", TextShape)
  , ("cik", TextShape)
  , ("sentiment", shapeFilingSentiment)
  ]

shapeFilingSentiment :: Shape
shapeFilingSentiment = ObjectShape
  [ ("negative", NumberShape)
  , ("positive", NumberShape)
  , ("polarity", NumberShape)
  , ("litigious", NumberShape)
  , ("uncertainty", NumberShape)
  , ("constraining", NumberShape)
  , ("modal-weak", NumberShape)
  , ("modal-strong", NumberShape)
  , ("modal-moderate", NumberShape)
  ]

shapeScanPattern :: Shape
shapeScanPattern = DynamicObject

shapeSearchFilter :: Shape
shapeSearchFilter = ObjectShape
  [ ("id", TextShape)
  , ("name", TextShape)
  ]

shapeSectorMetric :: Shape
shapeSectorMetric = ObjectShape
  [ ("region", TextShape)
  , ("data", (ArrayShape shapeSectorMetricData))
  ]

shapeSectorMetricData :: Shape
shapeSectorMetricData = ObjectShape
  [ ("sector", TextShape)
  , ("metrics", DynamicObject)
  ]

shapeSentiment :: Shape
shapeSentiment = ObjectShape
  [ ("bearishPercent", NumberShape)
  , ("bullishPercent", NumberShape)
  ]

shapeSimilarityIndex :: Shape
shapeSimilarityIndex = ObjectShape
  [ ("symbol", TextShape)
  , ("cik", TextShape)
  , ("similarity", (ArrayShape shapeSimilarityIndexInfo))
  ]

shapeSimilarityIndexInfo :: Shape
shapeSimilarityIndexInfo = ObjectShape
  [ ("cik", TextShape)
  , ("item1", NumberShape)
  , ("item1a", NumberShape)
  , ("item2", NumberShape)
  , ("item7", NumberShape)
  , ("item7a", NumberShape)
  , ("accessNumber", TextShape)
  , ("form", TextShape)
  , ("filedDate", TextShape)
  , ("acceptedDate", TextShape)
  , ("reportUrl", TextShape)
  , ("filingUrl", TextShape)
  ]

shapeSocialSentiment :: Shape
shapeSocialSentiment = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeSentimentContent))
  ]

shapeSentimentContent :: Shape
shapeSentimentContent = ObjectShape
  [ ("mention", IntegerShape)
  , ("positiveMention", IntegerShape)
  , ("negativeMention", IntegerShape)
  , ("positiveScore", NumberShape)
  , ("negativeScore", NumberShape)
  , ("score", NumberShape)
  , ("atTime", TextShape)
  ]

shapeSplit :: Shape
shapeSplit = ObjectShape
  [ ("symbol", TextShape)
  , ("date", TextShape)
  , ("fromFactor", NumberShape)
  , ("toFactor", NumberShape)
  ]

shapeStockCandles :: Shape
shapeStockCandles = ObjectShape
  [ ("o", (ArrayShape NumberShape))
  , ("h", (ArrayShape NumberShape))
  , ("l", (ArrayShape NumberShape))
  , ("c", (ArrayShape NumberShape))
  , ("v", (ArrayShape NumberShape))
  , ("t", (ArrayShape IntegerShape))
  , ("s", TextShape)
  ]

shapeStockPresentation :: Shape
shapeStockPresentation = ObjectShape
  [ ("symbol", TextShape)
  , ("res", (ArrayShape shapePresentationData))
  ]

shapePresentationData :: Shape
shapePresentationData = ObjectShape
  [ ("quarter", IntegerShape)
  , ("year", IntegerShape)
  , ("url", TextShape)
  , ("title", TextShape)
  , ("atTime", TextShape)
  ]

shapeStockSymbol :: Shape
shapeStockSymbol = ObjectShape
  [ ("description", TextShape)
  , ("displaySymbol", TextShape)
  , ("symbol", TextShape)
  , ("type", TextShape)
  , ("mic", TextShape)
  , ("figi", TextShape)
  , ("shareClassFIGI", TextShape)
  , ("currency", TextShape)
  , ("symbol2", TextShape)
  , ("isin", TextShape)
  ]

shapeStockTranscripts :: Shape
shapeStockTranscripts = ObjectShape
  [ ("id", TextShape)
  , ("title", TextShape)
  , ("time", TextShape)
  , ("year", IntegerShape)
  , ("quarter", IntegerShape)
  ]

shapeSupplyChainRelationships :: Shape
shapeSupplyChainRelationships = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeKeyCustomersSuppliers))
  ]

shapeKeyCustomersSuppliers :: Shape
shapeKeyCustomersSuppliers = ObjectShape
  [ ("symbol", TextShape)
  , ("name", TextShape)
  , ("country", TextShape)
  , ("industry", TextShape)
  , ("customer", BooleanShape)
  , ("supplier", BooleanShape)
  , ("oneMonthCorrelation", NumberShape)
  , ("oneYearCorrelation", NumberShape)
  , ("sixMonthCorrelation", NumberShape)
  , ("threeMonthCorrelation", NumberShape)
  , ("twoWeekCorrelation", NumberShape)
  , ("twoYearCorrelation", NumberShape)
  ]

shapeSupportResistance :: Shape
shapeSupportResistance = ObjectShape
  [ ("levels", (ArrayShape NumberShape))
  ]

shapeSymbolChange :: Shape
shapeSymbolChange = ObjectShape
  [ ("fromDate", TextShape)
  , ("toDate", TextShape)
  , ("data", (ArrayShape shapeSymbolChangeInfo))
  ]

shapeSymbolChangeInfo :: Shape
shapeSymbolChangeInfo = ObjectShape
  [ ("atDate", TextShape)
  , ("oldSymbol", TextShape)
  , ("newSymbol", TextShape)
  ]

shapeSymbolLookup :: Shape
shapeSymbolLookup = ObjectShape
  [ ("result", (ArrayShape shapeSymbolLookupInfo))
  , ("count", IntegerShape)
  ]

shapeSymbolLookupInfo :: Shape
shapeSymbolLookupInfo = ObjectShape
  [ ("description", TextShape)
  , ("displaySymbol", TextShape)
  , ("symbol", TextShape)
  , ("type", TextShape)
  ]

shapeTechnicalAnalysis :: Shape
shapeTechnicalAnalysis = ObjectShape
  [ ("count", shapeIndicator)
  , ("signal", TextShape)
  ]

shapeIndicator :: Shape
shapeIndicator = ObjectShape
  [ ("buy", IntegerShape)
  , ("neutral", IntegerShape)
  , ("sell", IntegerShape)
  ]

shapeTickData :: Shape
shapeTickData = ObjectShape
  [ ("s", TextShape)
  , ("skip", IntegerShape)
  , ("count", IntegerShape)
  , ("total", IntegerShape)
  , ("v", (ArrayShape NumberShape))
  , ("p", (ArrayShape NumberShape))
  , ("t", (ArrayShape IntegerShape))
  , ("x", (ArrayShape TextShape))
  , ("c", (ArrayShape (ArrayShape TextShape)))
  ]

shapeTransactions :: Shape
shapeTransactions = ObjectShape
  [ ("symbol", TextShape)
  , ("name", TextShape)
  , ("share", IntegerShape)
  , ("change", IntegerShape)
  , ("filingDate", TextShape)
  , ("transactionDate", TextShape)
  , ("transactionPrice", NumberShape)
  , ("transactionCode", TextShape)
  ]

shapeTranscriptContent :: Shape
shapeTranscriptContent = ObjectShape
  [ ("name", TextShape)
  , ("speech", (ArrayShape TextShape))
  , ("session", TextShape)
  ]

shapeTranscriptParticipant :: Shape
shapeTranscriptParticipant = ObjectShape
  [ ("name", TextShape)
  , ("description", TextShape)
  , ("role", TextShape)
  ]

shapeTrend :: Shape
shapeTrend = ObjectShape
  [ ("adx", NumberShape)
  , ("trending", BooleanShape)
  ]

shapeUpgradeDowngrade :: Shape
shapeUpgradeDowngrade = ObjectShape
  [ ("symbol", TextShape)
  , ("gradeTime", IntegerShape)
  , ("fromGrade", TextShape)
  , ("toGrade", TextShape)
  , ("company", TextShape)
  , ("action", TextShape)
  ]

shapeUsaSpendingResult :: Shape
shapeUsaSpendingResult = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeUsaSpending))
  ]

shapeUsaSpending :: Shape
shapeUsaSpending = ObjectShape
  [ ("symbol", TextShape)
  , ("recipientName", TextShape)
  , ("recipientParentName", TextShape)
  , ("awardDescription", TextShape)
  , ("country", TextShape)
  , ("actionDate", TextShape)
  , ("totalValue", NumberShape)
  , ("performanceStartDate", TextShape)
  , ("performanceEndDate", TextShape)
  , ("awardingAgencyName", TextShape)
  , ("awardingSubAgencyName", TextShape)
  , ("awardingOfficeName", TextShape)
  , ("performanceCountry", TextShape)
  , ("performanceCity", TextShape)
  , ("performanceCounty", TextShape)
  , ("performanceState", TextShape)
  , ("performanceZipCode", TextShape)
  , ("performanceCongressionalDistrict", TextShape)
  , ("naicsCode", TextShape)
  , ("permalink", TextShape)
  ]

shapeUsptoPatentResult :: Shape
shapeUsptoPatentResult = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeUsptoPatent))
  ]

shapeUsptoPatent :: Shape
shapeUsptoPatent = ObjectShape
  [ ("applicationNumber", TextShape)
  , ("companyFilingName", (ArrayShape TextShape))
  , ("filingDate", TextShape)
  , ("description", TextShape)
  , ("filingStatus", TextShape)
  , ("patentNumber", TextShape)
  , ("publicationDate", TextShape)
  , ("patentType", TextShape)
  , ("url", TextShape)
  ]

shapeVisaApplicationResult :: Shape
shapeVisaApplicationResult = ObjectShape
  [ ("symbol", TextShape)
  , ("data", (ArrayShape shapeVisaApplication))
  ]

shapeVisaApplication :: Shape
shapeVisaApplication = ObjectShape
  [ ("year", IntegerShape)
  , ("quarter", IntegerShape)
  , ("symbol", TextShape)
  , ("caseNumber", TextShape)
  , ("caseStatus", TextShape)
  , ("receivedDate", TextShape)
  , ("visaClass", TextShape)
  , ("jobTitle", TextShape)
  , ("socCode", TextShape)
  , ("fullTimePosition", TextShape)
  , ("beginDate", TextShape)
  , ("endDate", TextShape)
  , ("employerName", TextShape)
  , ("worksiteAddress", TextShape)
  , ("worksiteCity", TextShape)
  , ("worksiteCounty", TextShape)
  , ("worksiteState", TextShape)
  , ("worksitePostalCode", TextShape)
  , ("wageRangeFrom", NumberShape)
  , ("wageRangeTo", NumberShape)
  , ("wageUnitOfPay", TextShape)
  , ("wageLevel", TextShape)
  , ("h1bDependent", TextShape)
  ]

