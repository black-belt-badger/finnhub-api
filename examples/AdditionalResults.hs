{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Finnhub (QueryValue (QueryText), Response (Observed), interpretResponse)
import qualified Finnhub.Analyst as Analyst
import qualified Finnhub.CompanyData as Company
import Finnhub.MarketData
import Finnhub.Typed (typedValue)

main :: IO ()
main = do
  operation <- either (fail . show) pure (stockBidAsk [("symbol", QueryText "SYN")])
  case interpretResponse operation 200 "{\"b\":0.01234567890123456789,\"t\":1700000000000}" of
    Right (Observed result)
      | stockBidAskBid (typedValue result) == Just 0.01234567890123456789
      , stockBidAskTimestampMillis (typedValue result) == Just 1700000000000 -> pure ()
    other -> fail (show other)
  estimates <- either (fail . show) pure $
    Analyst.analystEstimates Analyst.Revenue [("symbol", QueryText "SYN")]
  case interpretResponse estimates 200 "{\"data\":[{\"revenueAvg\":0,\"revenueHigh\":3,\"numberAnalysts\":2}]}" of
    Right (Observed result)
      | Just [point] <- Analyst.analystEstimatesRows (typedValue result)
      , Analyst.estimateAverage point == Just 0
      , Analyst.estimateLow point == Nothing
      , Analyst.estimateAnalystCount point == Just 2 -> pure ()
    other -> fail (show other)
  ownership <- either (fail . show) pure $
    Company.fundOwnership [("symbol", QueryText "SYN")]
  case interpretResponse ownership 200 "{\"ownership\":[{\"name\":\"Synthetic Fund\",\"share\":0,\"filingDate\":\"2027-01-02\"}]}" of
    Right (Observed result)
      | Just [owner] <- Company.fundOwnershipOwnership (typedValue result)
      , Company.fundOwnerShare owner == Just 0
      , Company.fundOwnerFilingDate owner == Just "2027-01-02" -> pure ()
    other -> fail (show other)
  putStrLn "PASS synthetic typed REST consumers"
