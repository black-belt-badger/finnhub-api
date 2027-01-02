{-# LANGUAGE OverloadedStrings #-}

-- Expected requests and synthetic responses are independent test data.
-- Do not infer the paths, arguments or responses from the runtime catalog.
module Replay (replaySpec, localGetReplay, priceIds, financialIds, fundIds, alternativeIds, replayArguments) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), encode, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Lazy as Lazy
import Data.List (nub, sort)
import Data.Text (Text)
import Data.Text.Encoding (encodeUtf8)
import qualified Data.Text as Text
import Data.Time.Calendar (fromGregorian)
import Finnhub
import qualified Finnhub.Client as HTTP
import qualified HttpFixture as Peer
import Test.Hspec

data Replay = Replay Text Method Text Expectation (Maybe GetReplay)

data GetReplay = GetReplay
  [(Text, Text)] [(Text, QueryValue)] Fixture (Either ValidationError (Operation RestPayload))

priceIds :: [Text]
priceIds =
  [ "stock-nbbo", "stock-bidask", "stock-candles", "stock-basic-dividends", "stock-splits", "stock-tick"
  , "forex-candles", "forex-rates", "crypto-candles", "crypto-profile"
  , "technical-indicator", "pattern-recognition", "support-resistance", "aggregate-indicator"
  , "bond-price", "bond-profile", "bond-tick", "bond-yield-curve"
  ]

financialIds :: [Text]
financialIds =
  [ "company-capex-estimates", "company-dps-estimates", "company-ebit-estimates"
  , "company-ebitda-estimates", "company-eps-estimates", "company-fcf-estimates"
  , "company-gross-income-estimates", "historical-price-target", "company-net-income-estimates"
  , "company-ocf-estimates", "company-pretax-income-estimates", "price-target"
  , "company-revenue-estimates", "upgrade-downgrade", "isin-change"
  , "symbol-change", "institutional-ownership", "institutional-portfolio"
  , "institutional-profile", "news-sentiment", "press-releases"
  , "sector-metric", "stock-dividends", "company-executive"
  , "filings-sentiment", "financials", "fund-ownership"
  , "historical-employee-count", "historical-market-cap", "ownership"
  , "price-metrics", "company-profile", "revenue-breakdown"
  , "similarity-index"
  ]

fundIds :: [Text]
fundIds =
  [ "etfs-allocation", "etfs-country-exposure", "etfs-holdings"
  , "etfs-profile", "etfs-sector-exposure", "indices-constituents"
  , "economic-calendar", "economic-data", "economic-code"
  , "mutual-fund-country-exposure", "mutual-fund-eet", "mutual-fund-eet-pai"
  , "mutual-fund-holdings", "mutual-fund-profile", "mutual-fund-sector-exposure"
  ]

alternativeIds :: [Text]
alternativeIds =
  [ "bank-branch", "congressional-trading", "earnings-call-live"
  , "company-earnings-quality-score", "company-esg-score", "company-historical-esg-score"
  , "investment-themes", "stock-presentation", "social-sentiment"
  , "supply-chain-relationships", "transcripts", "transcripts-list"
  , "newsroom", "revenue-breakdown2"
  ]

-- Drive the same independent request and response fixtures through the real
-- HTTP client. The peer validates decoded query pairs in wire order.
localGetReplay :: [Text] -> Spec
localGetReplay names = describe "loopback GET replay" $ do
  it "has one independent fixture per requested operation" $
    shouldBe (sort [name | (name, _, _) <- entries]) (sort names)
  forM_ entries $ \(name, route, GetReplay query _ fixture built) ->
    it (Text.unpack name) $ Peer.tested $ do
      operation <- either (fail . show) pure built
      let wire = Lazy.toStrict (encode (fixtureValue fixture))
          server listener = do
            Peer.serve listener $ \socket request -> do
              shouldBe (Peer.requestVerb request) "GET"
              shouldBe (Peer.requestPath request) (encodeUtf8 ("/api/v1/" <> route))
              shouldBe (Peer.requestParameters request)
                [(encodeUtf8 key, Just (encodeUtf8 value)) | (key, value) <- query]
              shouldBe (lookup "x-finnhub-token" (Peer.requestHeaders request)) (Just "test-only")
              shouldBe (Peer.capturedBody request) ""
              Peer.reply socket "200 OK" [] wire
            Peer.serve listener $ \socket _ -> Peer.reply socket "429 Too Many Requests" [] "{"
      Peer.withPeer server $ \port -> do
        result <- HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock
          (HTTP.ClientConfig (HTTP.Loopback port) "test-only") $ \client -> do
            actual <- HTTP.execute client operation
            case actual of
              Right value -> checkFixture fixture value
              Left err -> expectationFailure (show err)
            HTTP.execute client operation >>= flip shouldBe (Left (HTTP.RejectedResponse RateLimited))
        shouldBe result (Right ())
  where
    entries = [(name, route, fixture) | Replay name GET route _ (Just fixture) <- catalog, name `elem` names]


replaySpec :: Spec
replaySpec = describe "offline REST replay" $ do
  it "covers each public ID and method/path exactly once" $ do
    let ids = [name | Replay name _ _ _ _ <- cases]
        routes = [(verb, route) | Replay _ verb route _ _ <- cases]
    length ids `shouldBe` 117
    nub ids `shouldBe` ids
    nub routes `shouldBe` routes
    sort ids `shouldBe` sort (map operationId supportedContracts)
    restPrefix `shouldBe` ["api", "v1"]
  forM_ cases $ \(Replay name _ _ check _) -> it (Text.unpack name) check
  where
    cases = dedicated ++ catalog

replay
  :: (Show a, Eq a)
  => Text -> Method -> Text -> [(Text, Text)] -> Maybe Value
  -> Either ValidationError (Operation a)
  -> (Operation a -> Expectation)
  -> Replay
replay name verb route query body built checkSuccess = Replay name verb route check Nothing
  where
    check = case built of
        Left err -> expectationFailure (show err)
        Right operation -> do
          let request = describeRequest operation
              contract = requestContract request
          operationId contract `shouldBe` name
          supportedContracts `shouldContain` [contract]
          method contract `shouldBe` verb
          pathSegments contract `shouldBe` Text.splitOn "/" route
          requestQuery request `shouldBe` query
          requestBody request `shouldBe` body
          checkSuccess operation
          interpretResponse operation 429 "{" `shouldBe` Left RateLimited

dedicated :: [Replay]
dedicated =
  [ replay "company-profile2" GET "stock/profile2" [("symbol", "SYN")] Nothing
      (companyProfile . BySymbol <$> symbol "SYN") $ \op ->
        case interpretResponse op 200 "{\"ticker\":\"SYN\"}" of
          Right (Observed profile) -> profileTicker profile `shouldBe` Just "SYN"
          result -> expectationFailure (show result)
  , replay "quote" GET "quote" [("symbol", "SYN")] Nothing
      (stockQuote <$> symbol "SYN") $ \op ->
        case interpretResponse op 200 "{\"c\":0}" of
          Right (Observed price) -> quoteCurrentPrice price `shouldBe` 0
          result -> expectationFailure (show result)
  , replay "global-filings-download" GET "global-filings/download" [("documentId", "doc/+7")] Nothing
      (downloadFiling <$> documentId "doc/+7") $ \op -> do
        let bytes = Bytes.pack [0, 255, 13, 10]
        interpretResponse op 200 bytes `shouldBe` Right (Observed bytes)
  , replay "global-filings-search" POST "global-filings/search" []
      (Just (object ["query" .= String "sample", "symbols" .= String "B,A"]))
      (searchFilings <$> filingSearch "sample" defaultFilingOptions
        { filingFilters = [(FilterSymbols, ["B", "A"])] }) $ \op ->
        interpretResponse op 200 "{\"count\":0,\"filings\":[]}" `shouldBe`
          Right (ExplicitNoData (SearchResults (Just 0) Nothing Nothing (Just [])))
  , replay "search-in-filing" POST "global-filings/search-in-filing" []
      (Just (object ["filingId" .= String "doc/+7", "query" .= String "cash"]))
      (searchInFiling "cash" "doc/+7") (checkPayload (emptyField "documents"))
  , replay "ai-chat" POST "ai-chat" []
      (Just (object ["messages" .= [message "system" "brief", message "user" "example"], "stream" .= False]))
      (aiChat [ChatMessage "system" "brief", ChatMessage "user" "example"] (Just False))
      (checkPayload (field "content" (String "synthetic")))
  ]
  where
    message role content = object ["role" .= String role, "content" .= String content]

-- Typed inputs are paired with the exact query text expected on the wire.
type Argument = (Text, QueryValue, Text)

raw :: Text -> Text -> Argument
raw key value = (key, QueryText value, value)

ticker, venue, securityId, resolution :: Argument
ticker = raw "symbol" "SYN"
venue = raw "exchange" "US"
securityId = raw "isin" "US0000000001"
resolution = raw "resolution" "5"

dates, datesForSymbol, seconds, candles, tickPage :: [Argument]
dates =
  [ ("from", QueryDate (fromGregorian 2024 2 29), "2024-02-29")
  , ("to", QueryDate (fromGregorian 2024 3 1), "2024-03-01")
  ]
datesForSymbol = ticker : dates
seconds = [("from", QueryInteger 1200, "1200"), ("to", QueryInteger 1500, "1500")]
candles = ticker : resolution : seconds
tickPage =
  [ ("date", QueryDate (fromGregorian 2024 2 29), "2024-02-29")
  , ("limit", QueryInteger 25, "25")
  , ("skip", QueryInteger 0, "0")
  ]

get :: RestEndpoint -> Text -> Text -> [Argument] -> Fixture -> Replay
get endpoint name route args fixture =
  case replay name GET route query Nothing built (checkPayload fixture) of
    Replay label verb path check _ -> Replay label verb path check (Just (GetReplay query inputs fixture built))
  where
    query = [(key, wire) | (key, _, wire) <- args]
    inputs = [(key, input) | (key, input, _) <- args]
    built = restOperation endpoint inputs

-- Reuse the independent input fixtures without sharing response assumptions.
replayArguments :: Text -> IO [(Text, QueryValue)]
replayArguments identifier = case [args | Replay name GET _ _ (Just (GetReplay _ args _ _)) <- catalog, name == identifier] of
  [args] -> pure args
  _ -> fail ("Missing query fixture for " ++ Text.unpack identifier)

data Fixture = Present Value | Absent Value

fixtureValue :: Fixture -> Value
fixtureValue (Present value) = value
fixtureValue (Absent value) = value

checkPayload :: Fixture -> Operation RestPayload -> Expectation
checkPayload fixture op =
  case interpretResponse op 200 (Lazy.toStrict (encode (fixtureValue fixture))) of
    Right value -> checkFixture fixture value
    Left err -> expectationFailure (show err)

checkFixture :: Fixture -> Response RestPayload -> Expectation
checkFixture fixture response =
  let expected = case fixture of
        Present value -> Observed value
        Absent value -> ExplicitNoData value
  in case response of
    Observed payload -> Observed (restPayloadJSON payload) `shouldBe` expected
    ExplicitNoData payload -> ExplicitNoData (restPayloadJSON payload) `shouldBe` expected
    other -> expectationFailure (show other)

field :: Key -> Value -> Fixture
field key value = Present (object [key .= value])

emptyField :: Key -> Fixture
emptyField key = Absent (object [key .= ([] :: [Value])])

row :: Key -> Value -> Fixture
row key value = Present (toJSON [object [key .= value]])

emptyArray, emptyData, noBars, noTicks :: Fixture
emptyArray = Absent (toJSON ([] :: [Value]))
emptyData = emptyField "data"
noBars = Absent (object ["s" .= String "no_data"])
noTicks = Absent (object ["count" .= Number 0])

catalog :: [Replay]
catalog =
  [ get FdaCommitteeMeetingCalendar "fda-committee-meeting-calendar" "fda-advisory-committee-calendar"
      [] (row "eventDescription" (String "hearing"))
  , get StockLobbying "stock-lobbying" "stock/lobbying" datesForSymbol emptyData
  , get StockUsaSpending "stock-usa-spending" "stock/usa-spending" datesForSymbol emptyData
  , get StockUsptoPatent "stock-uspto-patent" "stock/uspto-patent" datesForSymbol emptyData
  , get StockVisaApplication "stock-visa-application" "stock/visa-application" datesForSymbol emptyData
  , get CryptoExchanges "crypto-exchanges" "crypto/exchange" [] (Present (toJSON [String "EX"]))
  , get CryptoSymbols "crypto-symbols" "crypto/symbol" [raw "exchange" "EX"] (row "symbol" (String "EX:A"))
  , get Country "country" "country" [] (row "code2" (String "XY"))
  , get ForexExchanges "forex-exchanges" "forex/exchange" [] emptyArray
  , get ForexSymbols "forex-symbols" "forex/symbol" [raw "exchange" "FX"] (row "symbol" (String "FX:A/B"))
  , get EarningsCalendar "earnings-calendar" "calendar/earnings"
      [ticker, ("international", QueryBoolean False, "false")] (emptyField "earningsCalendar")
  , get CompanyEarnings "company-earnings" "stock/earnings" [ticker] (row "actual" (Number 0))
  , get RecommendationTrends "recommendation-trends" "stock/recommendation" [ticker] (row "hold" (Number 1))
  , get IpoCalendar "ipo-calendar" "calendar/ipo" dates (emptyField "ipoCalendar")
  , get CompanyNews "company-news" "company-news" datesForSymbol (row "headline" (String "update"))
  , get MarketNews "market-news" "news" [raw "category" "general"] (row "datetime" (Number 100))
  , get SymbolSearch "symbol-search" "search" [raw "q" "A+B & C", venue] (emptyField "result")
  , get Filings "filings" "stock/filings" [ticker] (row "form" (String "10-Q"))
  , get FinancialsReported "financials-reported" "stock/financials-reported" [ticker] emptyData
  , get InsiderSentiment "insider-sentiment" "stock/insider-sentiment" datesForSymbol emptyData
  , get InsiderTransactions "insider-transactions" "stock/insider-transactions" [raw "symbol" ""] emptyData
  , get MarketHoliday "market-holiday" "stock/market-holiday" [venue] emptyData
  , get MarketStatus "market-status" "stock/market-status" [venue] (field "isOpen" (Bool False))
  , get CompanyBasicFinancials "company-basic-financials" "stock/metric"
      [ticker, raw "metric" "all"] (field "metric" (object ["custom" .= Number 0]))
  , get CompanyPeers "company-peers" "stock/peers" [ticker] (Present (toJSON [String "OTHER"]))
  , get StockSymbols "stock-symbols" "stock/symbol" [venue] (row "symbol" (String "SYN"))

  , get AirlinePriceIndex "airline-price-index" "airline/price-index" (raw "airline" "XY" : dates) emptyData
  , get BankBranch "bank-branch" "bank-branch" [ticker] emptyData
  , get Covid19 "covid-19" "covid19/us" [] emptyArray
  , get CongressionalTrading "congressional-trading" "stock/congressional-trading" datesForSymbol emptyData
  , get EarningsCallLive "earnings-call-live" "stock/earnings-call-live" [ticker] (emptyField "event")
  , get CompanyEarningsQualityScore "company-earnings-quality-score" "stock/earnings-quality-score"
      [ticker, raw "freq" "annual"] emptyData
  , get CompanyEsgScore "company-esg-score" "stock/esg" [ticker] (field "totalESGScore" (Number 0))
  , get CompanyHistoricalEsgScore "company-historical-esg-score" "stock/historical-esg" [ticker] emptyData
  , get InvestmentThemes "investment-themes" "stock/investment-theme" [raw "theme" "sample"] emptyData
  , get StockPresentation "stock-presentation" "stock/presentation" [ticker] (field "res" (toJSON [object ["url" .= String "http://127.0.0.1:1/slides", "atTime" .= String "2024-02-29"]]))
  , get SocialSentiment "social-sentiment" "stock/social-sentiment" [ticker] emptyData
  , get SupplyChainRelationships "supply-chain-relationships" "stock/supply-chain" [ticker] emptyData
  , get Transcripts "transcripts" "stock/transcripts" [raw "id" "call+1"] (Present (object ["audio" .= String "http://127.0.0.1:1/recording", "transcript" .= [object ["name" .= String "Speaker", "speech" .= [String "Synthetic transcript"]]]]))
  , get TranscriptsList "transcripts-list" "stock/transcripts/list" [ticker] (emptyField "transcripts")

  , get BondPrice "bond-price" "bond/price" (securityId : seconds) noBars
  , get BondProfile "bond-profile" "bond/profile" [securityId] (field "coupon" (Number 0))
  , get BondTick "bond-tick" "bond/tick" ([securityId] ++ tickPage ++ [raw "exchange" "trace"]) noTicks
  , get BondYieldCurve "bond-yield-curve" "bond/yield-curve" [raw "code" "XY"] emptyData
  , get CryptoCandles "crypto-candles" "crypto/candle" candles noBars
  , get CryptoProfile "crypto-profile" "crypto/profile" [ticker] (field "name" (String "coin"))
  , get EtfsAllocation "etfs-allocation" "etf/allocation" [ticker] (field "data" (object ["largeBlend" .= Number 7]))
  , get EtfsCountryExposure "etfs-country-exposure" "etf/country" [ticker] (emptyField "countryExposure")
  , get EtfsHoldings "etfs-holdings" "etf/holdings" [ticker] (Present (object ["atDate" .= String "2024-02-29", "holdings" .= [object ["cusip" .= String "000000001", "percent" .= Number 0.1234567890123456789]]]))
  , get EtfsProfile "etfs-profile" "etf/profile" [ticker] (field "profile" (object ["nav" .= Number 123]))
  , get EtfsSectorExposure "etfs-sector-exposure" "etf/sector" [ticker] (emptyField "sectorExposure")
  , get IndicesConstituents "indices-constituents" "index/constituents" [ticker] (emptyField "constituents")
  , get EconomicCalendar "economic-calendar" "calendar/economic" dates (emptyField "economicCalendar")
  , get EconomicData "economic-data" "economic" [raw "code" "SYN.Q"] (field "data" (toJSON [object ["date" .= String "2024-02-29", "value" .= Number 0], object ["date" .= String "2024-11-30", "value" .= Null]]))
  , get EconomicCode "economic-code" "economic/code" [] (row "code" (String "SYN"))
  , get Newsroom "newsroom" "stock/newsroom" [ticker] emptyData
  , get RevenueBreakdown2 "revenue-breakdown2" "stock/revenue-breakdown2"
      [ticker] (field "data" (object ["synthetic" .= Number 3]))
  , get ForexCandles "forex-candles" "forex/candle" candles noBars
  , get ForexRates "forex-rates" "forex/rates" [raw "base" "USD"] (field "quote" (object ["EUR" .= Number 1]))
  , get GlobalFilingsSearchFilter "global-filings-search-filter" "global-filings/filter"
      [raw "field" "forms"] (row "name" (String "form"))
  , get InternationalFilings "international-filings" "stock/international-filings" [ticker] emptyArray

  , get MutualFundCountryExposure "mutual-fund-country-exposure" "mutual-fund/country" [ticker] (emptyField "countryExposure")
  , get MutualFundEet "mutual-fund-eet" "mutual-fund/eet" [securityId] (field "isin" (String "US0000000001"))
  , get MutualFundEetPai "mutual-fund-eet-pai" "mutual-fund/eet-pai" [securityId] (Present (object ["isin" .= String "US0000000001", "data" .= object ["syntheticIntensity" .= Number 0, "syntheticCoverage" .= Null]]))
  , get MutualFundHoldings "mutual-fund-holdings" "mutual-fund/holdings" [ticker] (emptyField "holdings")
  , get MutualFundProfile "mutual-fund-profile" "mutual-fund/profile"
      [ticker] (field "profile" (object ["name" .= String "sample fund"]))
  , get MutualFundSectorExposure "mutual-fund-sector-exposure" "mutual-fund/sector" [ticker] (emptyField "sectorExposure")

  , get CompanyCapexEstimates "company-capex-estimates" "stock/capex-estimate" [ticker] emptyData
  , get CompanyDpsEstimates "company-dps-estimates" "stock/dps-estimate" [ticker] emptyData
  , get CompanyEbitEstimates "company-ebit-estimates" "stock/ebit-estimate" [ticker] emptyData
  , get CompanyEbitdaEstimates "company-ebitda-estimates" "stock/ebitda-estimate" [ticker] emptyData
  , get CompanyEpsEstimates "company-eps-estimates" "stock/eps-estimate" [ticker, raw "freq" "quarterly"] emptyData
  , get CompanyFcfEstimates "company-fcf-estimates" "stock/fcf-estimate" [ticker] emptyData
  , get CompanyGrossIncomeEstimates "company-gross-income-estimates" "stock/gross-income-estimate" [ticker] emptyData
  , get HistoricalPriceTarget "historical-price-target" "stock/historical-price-target" [ticker] emptyData
  , get CompanyNetIncomeEstimates "company-net-income-estimates" "stock/net-income-estimate" [ticker] emptyData
  , get CompanyOcfEstimates "company-ocf-estimates" "stock/ocf-estimate" [ticker] emptyData
  , get CompanyPretaxIncomeEstimates "company-pretax-income-estimates" "stock/pretax-income-estimate" [ticker] emptyData
  , get PriceTarget "price-target" "stock/price-target" [ticker] (field "targetMean" (Number 23))
  , get CompanyRevenueEstimates "company-revenue-estimates" "stock/revenue-estimate" [ticker] emptyData
  , get UpgradeDowngrade "upgrade-downgrade" "stock/upgrade-downgrade" datesForSymbol (Present (toJSON [object ["symbol" .= String "SYN", "fromGrade" .= String "Hold", "toGrade" .= String "Buy", "gradeTime" .= Number 1709164800]]))

  , get IsinChange "isin-change" "ca/isin-change" dates emptyData
  , get SymbolChange "symbol-change" "ca/symbol-change" dates emptyData
  , get InstitutionalOwnership "institutional-ownership" "institutional/ownership"
      (ticker : raw "cusip" "000000001" : dates) emptyData
  , get InstitutionalPortfolio "institutional-portfolio" "institutional/portfolio" (raw "cik" "0000001234" : dates) emptyData
  , get InstitutionalProfile "institutional-profile" "institutional/profile" [raw "cik" "0000001234"] emptyData
  , get NewsSentiment "news-sentiment" "news-sentiment" [ticker] (field "companyNewsScore" (Number 0))
  , get PressReleases "press-releases" "press-releases" [ticker] (emptyField "majorDevelopment")
  , get SectorMetric "sector-metric" "sector/metrics" [raw "region" "US"] emptyData
  , get StockDividends "stock-dividends" "stock/dividend" datesForSymbol (row "amount" (Number 1))
  , get CompanyExecutive "company-executive" "stock/executive" [ticker] (emptyField "executive")
  , get FilingsSentiment "filings-sentiment" "stock/filings-sentiment"
      [raw "accessNumber" "sample-1"] (field "sentiment" (object ["positive" .= Number 1]))
  , get Financials "financials" "stock/financials"
      [ticker, raw "statement" "cf", raw "freq" "ytd"] (emptyField "financials")
  , get FundOwnership "fund-ownership" "stock/fund-ownership" [ticker] (emptyField "ownership")
  , get HistoricalEmployeeCount "historical-employee-count" "stock/historical-employee-count" datesForSymbol emptyData
  , get HistoricalMarketCap "historical-market-cap" "stock/historical-market-cap" datesForSymbol emptyData
  , get Ownership "ownership" "stock/ownership" [ticker] (emptyField "ownership")
  , get PriceMetrics "price-metrics" "stock/price-metric" [ticker] (field "data" (object ["price" .= Number 4]))
  , get LegacyCompanyProfile "company-profile" "stock/profile" [securityId] (field "employeeTotal" (String "007"))
  , get RevenueBreakdown "revenue-breakdown" "stock/revenue-breakdown" [ticker] emptyData
  , get SimilarityIndex "similarity-index" "stock/similarity-index" [ticker] (emptyField "similarity")

  , get StockNbbo "stock-nbbo" "stock/bbo" (ticker : tickPage) noTicks
  , get StockBidask "stock-bidask" "stock/bidask" [ticker] (field "b" (Number 10))
  , get StockCandles "stock-candles" "stock/candle" candles noBars
  , get StockBasicDividends "stock-basic-dividends" "stock/dividend2" [ticker] (field "data" (toJSON [object ["exDate" .= String "2024-02-29", "amount" .= Number 0.125]]))
  , get StockSplits "stock-splits" "stock/split" datesForSymbol (Present (toJSON [object ["date" .= String "2024-02-29", "fromFactor" .= Number 1, "toFactor" .= Number 2]]))
  , get StockTick "stock-tick" "stock/tick" (ticker : tickPage) noTicks
  , get TechnicalIndicator "technical-indicator" "indicator"
      (candles ++ [raw "indicator" "sma"]) (field "sma" (toJSON [Number 12]))
  , get PatternRecognition "pattern-recognition" "scan/pattern"
      [ticker, resolution] (field "points" (toJSON [object ["x" .= Number 10]]))
  , get SupportResistance "support-resistance" "scan/support-resistance"
      [ticker, resolution] (field "levels" (toJSON [Number 100]))
  , get AggregateIndicator "aggregate-indicator" "scan/technical-indicator"
      [ticker, resolution] (field "trend" (object ["trending" .= Bool False]))
  ]
