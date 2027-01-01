{-# LANGUAGE OverloadedStrings #-}

module TypedSpec (typedSpec) where

import Data.Aeson (eitherDecodeStrict')
import Data.ByteString (ByteString)
import Finnhub (Operation, Response (..), ResponseError (..), ValidationError, describeRequest,
                interpretResponse, quoteCurrentPrice, requestQuery, stockQuote, symbol)
import qualified Finnhub.Discovery as D
import Finnhub.Typed (TypedPayload, typedJSON, typedValue)
import Test.Hspec

typedSpec :: Spec
typedSpec = describe "typed discovery" $ do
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
