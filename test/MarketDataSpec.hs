{-# LANGUAGE OverloadedStrings #-}

module MarketDataSpec (marketDataSpec) where

import AdditionalViews (viewCase)
import Finnhub.MarketData
import Test.Hspec

marketDataSpec :: Spec
marketDataSpec = describe "MarketData result views" $ do
  viewCase "stock-bidask" stockBidAsk
    "{\"b\":0.125,\"syntheticExtension\":null}" "{\"b\":null}" "{\"b\":true}"
  viewCase "stock-splits" stockSplits
    "[{\"date\":\"2027-01-02\",\"syntheticExtension\":null}]" "[]" "[{\"date\":true}]"
  viewCase "stock-basic-dividends" basicDividends
    "{\"data\":[{\"exDate\":\"2027-01-02\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "forex-rates" forexRates
    "{\"quote\":{\"SYN\":0},\"syntheticExtension\":null}" "{\"quote\":null}" "{\"quote\":true}"
  viewCase "crypto-profile" cryptoProfile
    "{\"name\":\"SYN\",\"syntheticExtension\":null}" "{\"name\":null}" "{\"name\":true}"
  viewCase "pattern-recognition" patternRecognition
    "{\"points\":[{\"SYN\":0}],\"syntheticExtension\":null}" "{\"points\":[]}" "{\"points\":true}"
  viewCase "support-resistance" supportResistance
    "{\"levels\":[0.125],\"syntheticExtension\":null}" "{\"levels\":[]}" "{\"levels\":true}"
  viewCase "aggregate-indicator" aggregateIndicator
    "{\"trend\":{\"adx\":0.125},\"syntheticExtension\":null}" "{\"trend\":null}" "{\"trend\":true}"
  viewCase "bond-profile" bondProfile
    "{\"coupon\":0.125,\"syntheticExtension\":null}" "{\"coupon\":null}" "{\"coupon\":true}"
  viewCase "bond-price" bondPrice
    "{\"s\":\"ok\",\"c\":[0.125],\"t\":[1700000000]}" "{\"s\":\"no_data\"}" "{\"s\":\"ok\",\"c\":[false],\"t\":[1700000000]}"
  viewCase "bond-yield-curve" bondYieldCurve
    "{\"data\":[{\"d\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "technical-indicator" (\args -> technicalIndicator args [("timeperiod", "14")])
    "{\"s\":\"ok\",\"t\":[1700000000],\"sma\":[0.125]}" "{\"s\":\"no_data\"}" "{\"sma\":[false]}"
