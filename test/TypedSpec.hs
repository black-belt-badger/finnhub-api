{-# LANGUAGE OverloadedStrings #-}

module TypedSpec (typedSpec) where

import Data.Aeson (Value (..), eitherDecodeStrict', encode, object, (.=))
import qualified Data.Aeson.KeyMap as Fields
import Data.ByteString (ByteString)
import qualified Data.ByteString.Lazy as Lazy
import Data.Time.Calendar (fromGregorian)
import Finnhub (Operation, Response (..), ResponseError (..), ValidationError (..), describeRequest,
                interpretResponse, quoteCurrentPrice, requestQuery, stockQuote, symbol)
import qualified Finnhub.Discovery as D
import qualified Finnhub.Events as E
import qualified Finnhub.Fundamentals as F
import Finnhub.Typed (DateRange (..), SymbolRows (rows), TypedPayload, typedJSON, typedValue)
import Test.Hspec

typedSpec :: Spec
typedSpec = discoverySpec >> eventsSpec >> fundamentalsSpec

discoverySpec :: Spec
discoverySpec = describe "typed discovery" $ do
  it "searches for an exchange-specific symbol and builds its quote" $ do
    operation <- built (D.searchSymbols "Acme + Co" (Just "US"))
    shouldBe (requestQuery (describeRequest operation)) [("q", "Acme + Co"), ("exchange", "US")]
    let bytes = "{\"count\":1,\"result\":[{\"symbol\":\"SYN.A\",\"displaySymbol\":\"SYNA\",\"future\":true}]}"
    payload <- observed operation bytes
    shouldBe (Right (typedJSON payload)) (eitherDecodeStrict' bytes)
    case D.matches (typedValue payload) of
      Just [hit] -> do
        shouldBe (D.hitDisplaySymbol hit) (Just "SYNA")
        shouldBe (D.hitDescription hit) Nothing
        identifier <- maybe (fail "missing symbol") (built . symbol) (D.hitSymbol hit)
        let quote = stockQuote identifier
        shouldBe (requestQuery (describeRequest quote)) [("symbol", "SYN.A")]
        quoteCurrentPrice <$> observed quote "{\"c\":0}" >>= flip shouldBe 0
      other -> expectationFailure (show other)
  it "distinguishes an empty search from sparse metadata and rejects wrong types" $ do
    operation <- built (D.searchSymbols "unknown" Nothing)
    shouldBe (requestQuery (describeRequest operation)) [("q", "unknown")]
    case interpretResponse operation 200 "{\"count\":0,\"result\":[]}" of
      Right (ExplicitNoData payload) -> shouldBe (D.matches (typedValue payload)) (Just [])
      other -> expectationFailure (show other)
    case interpretResponse operation 200 "{\"count\":0}" of
      Right (InconclusiveWith payload) -> shouldBe (D.matches (typedValue payload)) Nothing
      other -> expectationFailure (show other)
    shouldBe (interpretResponse operation 401 "{") (Left AuthenticationFailed)
    shouldSatisfy (interpretResponse operation 200 "{\"result\":[{\"symbol\":42}]}") isShapeFailure
  it "keeps MICs, early closures and market time zones" $ do
    listing <- built (D.stockSymbols "US" (D.StockFilters (Just "XNAS") Nothing (Just "USD")))
    shouldBe (requestQuery (describeRequest listing)) [("exchange", "US"), ("mic", "XNAS"), ("currency", "USD")]
    listed <- view listing "[{\"symbol\":\"SYNA\",\"mic\":\"XNAS\"}]"
    shouldBe (map D.listingMic listed) [Just "XNAS"]
    status <- built (D.marketStatus "US")
    session <- view status "{\"isOpen\":false,\"timezone\":\"America/New_York\",\"t\":0}"
    shouldBe (D.sessionOpen session) (Just False)
    shouldBe (D.sessionTimeZone session) (Just "America/New_York")
    shouldBe (D.sessionTimestampSeconds session) (Just 0)
    holiday <- built (D.marketHolidays "US")
    calendar <- view holiday "{\"timezone\":\"America/New_York\",\"data\":[{\"atDate\":\"2026-11-27\",\"tradingHour\":\"09:30-13:00\"}]}"
    shouldBe (D.holidaysTimeZone calendar) (Just "America/New_York")
    shouldBe (fmap (map D.holidayTradingHours) (D.holidays calendar)) (Just [Just "09:30-13:00"])
  it "keeps venue symbols and country codes verbatim" $ do
    matchesAtVenue D.cryptoExchanges D.cryptoSymbols "SYNEX:COIN/USD" "[{\"symbol\":\"SYNEX:COIN/USD\"}]"
    matchesAtVenue D.forexExchanges D.forexSymbols "SYNEX:EUR_USD" "[{\"symbol\":\"SYNEX:EUR_USD\"}]"
    operation <- built D.countries
    rows <- view operation "[{\"codeNo\":\"008\",\"currencyCode\":\"SYN\",\"countryRiskPremium\":0}]"
    shouldBe (map D.countryNumericCode rows) [Just "008"]
    shouldBe (map D.countryRiskPremium rows) [Just 0]
  where
    matchesAtVenue exchanges symbols ticker bytes = do
      listing <- built exchanges
      view listing "[\"SYNEX\"]" >>= flip shouldBe ["SYNEX"]
      operation <- built (symbols "SYNEX")
      shouldBe (requestQuery (describeRequest operation)) [("exchange", "SYNEX")]
      actual <- view operation bytes
      shouldBe (map D.venueSymbol actual) [Just ticker]

built :: Either ValidationError a -> IO a
built = either (fail . show) pure

observed :: Show a => Operation a -> ByteString -> IO a
observed operation bytes = case interpretResponse operation 200 bytes of
  Right (Observed result) -> pure result
  other -> fail ("expected observation, got " ++ show other)

view :: Show a => Operation (TypedPayload a) -> ByteString -> IO a
view operation bytes = typedValue <$> observed operation bytes

isShapeFailure :: Either ResponseError a -> Bool
isShapeFailure (Left (ResponseShapeMismatch _)) = True
isShapeFailure _ = False

eventsSpec :: Spec
eventsSpec = describe "typed news and calendars" $ do
  it "keeps article IDs, epoch seconds and inert links, and accepts an ID cursor" $ do
    operation <- built (E.marketNews E.GeneralNews (Just 9007199254740993))
    shouldBe (requestQuery (describeRequest operation))
      [("category", "general"), ("minId", "9007199254740993")]
    articles <- view operation "[{\"id\":9007199254740994,\"datetime\":0,\"url\":\"https://example.invalid/story\"}]"
    shouldBe (map E.articleId articles) [Just 9007199254740994]
    shouldBe (map E.articleTimestampSeconds articles) [Just 0]
    shouldBe (map E.articleUrl articles) [Just "https://example.invalid/story"]
    company <- built (E.companyNews "SYN" range)
    case interpretResponse company 200 "[]" of
      Right (ExplicitNoData payload) -> shouldBe (typedValue payload) []
      other -> expectationFailure (show other)
  it "joins an earnings event to surprise history by complete fiscal keys" $ do
    calendar <- built (E.earningsCalendar (E.EarningsFilter Nothing Nothing (Just "SYN") (Just False)))
    shouldBe (requestQuery (describeRequest calendar)) [("symbol", "SYN"), ("international", "false")]
    events <- view calendar "{\"earningsCalendar\":[{\"symbol\":\"SYN\",\"year\":2026,\"quarter\":4,\"epsEstimate\":0,\"epsActual\":null}]}"
    operation <- built (E.companyEarnings "SYN" (Just 4))
    shouldBe (requestQuery (describeRequest operation)) [("symbol", "SYN"), ("limit", "4")]
    history <- view operation "[{\"symbol\":\"SYN\",\"year\":2026,\"quarter\":4,\"actual\":0},{\"symbol\":\"SYN\",\"year\":2026,\"quarter\":3,\"actual\":null}]"
    let joined = [ (E.eventEpsActual event, E.eventEpsEstimate event, E.surpriseActual surprise)
                 | event <- maybe [] id (E.earningsEvents events)
                 , Just ticker <- [E.eventSymbol event], Just year <- [E.eventYear event]
                 , Just quarter <- [E.eventQuarter event], surprise <- history
                 , (Just ticker, Just year, Just quarter) ==
                     (E.surpriseSymbol surprise, E.surpriseYear surprise, E.surpriseQuarter surprise) ]
    shouldBe joined [(Nothing, Just 0, Just 0)]
    shouldBe (map E.surpriseActual history) [Just 0, Nothing]
  it "preserves zero recommendation counts and IPO price ranges" $ do
    recs <- built (E.recommendationTrends "SYN")
    rows <- view recs "[{\"symbol\":\"SYN\",\"hold\":0}]"
    shouldBe (map E.recommendationHold rows) [Just 0]
    ipo <- built (E.ipoCalendar range)
    shouldBe (requestQuery (describeRequest ipo)) [("from", "2024-02-29"), ("to", "2024-03-01")]
    calendar <- view ipo "{\"ipoCalendar\":[{\"price\":\"12.50-15.00\",\"symbol\":\"SYN\"}]}"
    shouldBe (fmap (map E.ipoPriceDescription) (E.ipoEvents calendar)) (Just [Just "12.50-15.00"])
    case interpretResponse ipo 200 "{\"ipoCalendar\":[]}" of
      Right (ExplicitNoData payload) -> shouldBe (E.ipoEvents (typedValue payload)) (Just [])
      other -> expectationFailure (show other)
  where
    range = DateRange (fromGregorian 2024 2 29) (fromGregorian 2024 3 1)

fundamentalsSpec :: Spec
fundamentalsSpec = describe "typed company data" $ do
  it "selects peer grouping and distinguishes a zero metric from absence" $ do
    peers <- built (F.companyPeers "SYN" (Just F.BySubIndustry))
    shouldBe (requestQuery (describeRequest peers)) [("symbol", "SYN"), ("grouping", "subIndustry")]
    view peers "[\"OTHER\"]" >>= flip shouldBe ["OTHER"]
    financials <- built (F.companyBasicFinancials "SYN")
    financial <- view financials "{\"metric\":{\"custom\":0,\"missing\":null}}"
    shouldBe (F.metrics financial >>= Fields.lookup "custom") (Just (Number 0))
    shouldBe (F.metrics financial >>= Fields.lookup "missing") (Just Null)
    shouldBe (F.metrics financial >>= Fields.lookup "absent") Nothing
  it "keeps filing filters distinct and preserves a complete 250-row page" $ do
    let filterFor scope = F.FilingFilter scope Nothing Nothing Nothing
        row n = object ["accessNumber" .= String (if n == 250 then "last" else "other")]
    latest <- built (F.filings (filterFor F.AllFilers))
    issuer <- built (F.filings (filterFor (F.FilingCik "0000123456")))
    selected <- built (F.filings (filterFor (F.FilingAccession "0000123456-26-000001")))
    shouldBe (requestQuery (describeRequest latest)) []
    shouldBe (requestQuery (describeRequest issuer)) [("cik", "0000123456")]
    shouldBe (requestQuery (describeRequest selected)) [("accessNumber", "0000123456-26-000001")]
    filings <- view latest (Lazy.toStrict (encode (map row [1 .. 250 :: Int])))
    shouldBe (length filings) 250
    shouldBe (map F.filingAccession (drop 249 filings)) [Just "last"]
  it "preserves whole reported statements with their original concepts and units" $ do
    operation <- built (F.financialsReported (F.ReportFilter (F.FilingSymbol "SYN")
      (Just F.QuarterlyReports) Nothing Nothing))
    shouldBe (requestQuery (describeRequest operation)) [("symbol", "SYN"), ("freq", "quarterly")]
    let bytes = "{\"data\":[{\"quarter\":4,\"report\":{\"bs\":[{\"concept\":\"custom:Cash\",\"unit\":\"USD\",\"value\":0,\"extension\":true}]}}]}"
        expected = eitherDecodeStrict' "{\"bs\":[{\"concept\":\"custom:Cash\",\"unit\":\"USD\",\"value\":0,\"extension\":true}]}"
    report <- view operation bytes
    shouldBe (fmap (map F.reportSections) (F.reportedRows report)) (Just [either (const Nothing) Just expected])
  it "preserves the blank latest-insider query and the 100-row response" $ do
    shouldBe (() <$ F.insiderTransactions (F.TransactionsFor "") Nothing Nothing) (Left (BlankInput "symbol"))
    operation <- built (F.insiderTransactions F.LatestTransactions Nothing Nothing)
    shouldBe (requestQuery (describeRequest operation)) [("symbol", "")]
    let row n = object ["share" .= n, "transactionPrice" .= Number 0]
    envelope <- view operation (Lazy.toStrict (encode (object ["data" .= map row [1 .. 100 :: Int]])))
    shouldBe (fmap length (rows envelope)) (Just 100)
    shouldBe (fmap (map F.insiderShares . drop 99) (rows envelope)) (Just [Just 100])
    shouldBe (fmap (map F.insiderTransactionPrice . take 1) (rows envelope)) (Just [Just 0])
    sentiment <- built (F.insiderSentiment "SYN" (DateRange (fromGregorian 2026 1 1) (fromGregorian 2026 2 1)))
    dataRows <- view sentiment "{\"symbol\":\"SYN\",\"data\":[{\"month\":1,\"change\":null,\"mspr\":0}]}"
    shouldBe (fmap (map F.sentimentChange) (rows dataRows)) (Just [Nothing])
    shouldBe (fmap (map F.sentimentMspr) (rows dataRows)) (Just [Just 0])
