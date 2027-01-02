{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Finnhub (QueryValue (QueryText), Response (Observed), interpretResponse)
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
  putStrLn "PASS synthetic typed REST consumers"
