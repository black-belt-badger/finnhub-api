{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Finnhub (ChatMessage (..), QueryValue (QueryText), Response (Observed), interpretResponse)
import qualified Finnhub.Analyst as Analyst
import qualified Finnhub.CompanyData as Company
import qualified Finnhub.EnterpriseData as Enterprise
import qualified Finnhub.FundData as Funds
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
  calendar <- either (fail . show) pure (Funds.economicCalendar [])
  case interpretResponse calendar 200 "{\"economicCalendar\":[{\"actual\":0,\"unit\":\"%\",\"time\":\"2027-01-02 12:00:00\"}]}" of
    Right (Observed result)
      | Just [release] <- Funds.economicCalendarResultsEconomicCalendar (typedValue result)
      , Funds.economicReleaseActual release == Just 0
      , Funds.economicReleaseEstimate release == Nothing
      , Funds.economicReleaseUnit release == Just "%" -> pure ()
    other -> fail (show other)
  chat <- either (fail . show) pure (Enterprise.chatResponse [ChatMessage "user" "Synthetic question"])
  case interpretResponse chat 200 "{\"content\":\"Synthetic answer\",\"widgets\":[\"note\",{\"custom\":true}]}" of
    Right (Observed result)
      | Just [Enterprise.ChatText "note", Enterprise.ChatObject _] <-
          Enterprise.chatResponseWidgets (typedValue result) -> pure ()
    other -> fail (show other)
  putStrLn "PASS synthetic typed REST consumers"
