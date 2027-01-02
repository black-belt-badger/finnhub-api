{-# LANGUAGE OverloadedStrings #-}

module StatementsSpec (statementsSpec) where

import Control.Monad (forM_, void)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.ByteString as Bytes
import Data.Time.Calendar (fromGregorian)
import Finnhub
import Finnhub.Statements
import Finnhub.Typed (DateRange (..), TypedPayload, typedJSON, typedValue)
import Test.Hspec

statementsSpec :: Spec
statementsSpec = describe "financial statement consumers" $ do
  it "keeps statement currency, periods and precise dynamic financial values" $ do
    operation <- build (financialStatements "SYN" IncomeStatement TrailingTwelveMonths (Just False))
    let wire = "{\"symbol\":\"SYN\",\"financials\":[{\"period\":\"2024-02-29\",\"currency\":\"USD\",\"netIncome\":123456789012345.6789}]}"
        row = object ["period" .= String "2024-02-29", "currency" .= String "USD", "netIncome" .= Number 123456789012345.6789]
    requestQuery (describeRequest operation) `shouldBe`
      [("symbol","SYN"),("statement","ic"),("freq","ttm"),("preliminary","false")]
    payload <- view operation wire
    typedValue payload `shouldSatisfy` ((== Just 1) . fmap length . statementRows)
    typedJSON payload `shouldBe` object ["symbol" .= String "SYN", "financials" .= [row]]
    (() <$ financialStatements "SYN" BalanceSheet YearToDate Nothing) `shouldSatisfy` either (const True) (const False)

  it "keeps missing EPS estimates and zero distinct within an exact fiscal period" $ do
    operation <- build (earningsEstimates "SYN" (Just QuarterlyEstimates))
    payload <- view operation "{\"symbol\":\"SYN\",\"freq\":\"quarterly\",\"data\":[{\"period\":\"2024-02-29\",\"year\":2024,\"quarter\":1,\"epsAvg\":0,\"epsHigh\":1.234567890123456789,\"epsLow\":null}]}"
    typedValue payload `shouldBe` EarningsEstimates (Just "SYN") (Just "quarterly")
      (Just [EarningsEstimate (Just "2024-02-29") (Just 2024) (Just 1) (Just 0) (Just 1.234567890123456789) Nothing Nothing])

  it "preserves both employee counts and keeps identifiers opaque" $ do
    identity <- ByCusip <$> build (cusip "000000001")
    operation <- build (fullCompanyProfile identity)
    requestQuery (describeRequest operation) `shouldBe` [("cusip","000000001")]
    numeric <- view operation "{\"ticker\":\"SYN\",\"employeeTotal\":1300}"
    label <- view operation "{\"ticker\":\"SYN\",\"employeeTotal\":\"1,300\"}"
    fullEmployeeCount (typedValue numeric) `shouldBe` Just (EmployeeNumber 1300)
    fullEmployeeCount (typedValue label) `shouldBe` Just (EmployeeText "1,300")

  it "preserves leap-day 13F bounds, sparse holdings and explicit end of results" $ do
    let range = DateRange (fromGregorian 2024 2 29) (fromGregorian 2024 3 1)
    operation <- build (institutionalPortfolio "0000000123" range)
    requestQuery (describeRequest operation) `shouldBe`
      [("cik","0000000123"),("from","2024-02-29"),("to","2024-03-01")]
    payload <- view operation "{\"cik\":\"0000000123\",\"data\":[{\"reportDate\":\"2024-02-29\",\"portfolio\":[{\"cusip\":\"000000001\",\"value\":0,\"share\":null}]}]}"
    case institutionReports (typedValue payload) of
      Just [InstitutionalReport _ _ (Just [position])] -> do
        positionCusip position `shouldBe` Just "000000001"
        positionShares position `shouldBe` Nothing
        positionValue position `shouldBe` Just 0
      other -> expectationFailure (show other)
    case interpretResponse operation 200 "{\"data\":[]}" of
      Right (ExplicitNoData result) -> institutionReports (typedValue result) `shouldBe` Just []
      other -> expectationFailure (show other)

  describe "institutional one-year window" $ do
    let generic endpoint identifiers (DateRange first lastDay) =
          void (restOperation endpoint (identifiers ++ [("from", QueryDate first), ("to", QueryDate lastDay)]))
        builders =
          [ ("typed ownership", void . institutionalOwnership "SYN" "000000001")
          , ("typed portfolio", void . institutionalPortfolio "0000000123")
          , ("generic ownership", generic InstitutionalOwnership [("symbol", QueryText "SYN"), ("cusip", QueryText "000000001")])
          , ("generic portfolio", generic InstitutionalPortfolio [("cik", QueryText "0000000123")])
          ]
        ordinaryStart = fromGregorian 2023 3 1
        leapStart = fromGregorian 2024 2 29
    forM_ builders $ \(name, request) -> describe name $ do
      it "accepts the calendar anniversary across a leap day" $
        request (DateRange ordinaryStart (fromGregorian 2024 3 1)) `shouldBe` Right ()
      it "rejects the day after the calendar anniversary" $
        request (DateRange ordinaryStart (fromGregorian 2024 3 2)) `shouldBe` Left (InvalidInput "to")
      it "accepts February 28 in the year after a February 29 start" $
        request (DateRange leapStart (fromGregorian 2025 2 28)) `shouldBe` Right ()
      it "rejects March 1 in the year after a February 29 start" $
        request (DateRange leapStart (fromGregorian 2025 3 1)) `shouldBe` Left (InvalidInput "to")
      it "reports reversed dates separately" $
        request (DateRange leapStart ordinaryStart) `shouldBe` Left ReversedDates

build :: Show e => Either e a -> IO a
build = either (fail . show) pure

view :: Show a => Operation (TypedPayload a) -> Bytes.ByteString -> IO (TypedPayload a)
view operation bytes = case interpretResponse operation 200 bytes of
  Right (Observed result) -> pure result
  other -> fail (show other)
