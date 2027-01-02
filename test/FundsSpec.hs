{-# LANGUAGE OverloadedStrings #-}

module FundsSpec (fundsSpec) where

import qualified Data.ByteString as Bytes
import Data.Time.Calendar (fromGregorian)
import Finnhub
import Finnhub.Funds
import Finnhub.Typed (TypedPayload, typedValue)
import Test.Hspec

fundsSpec :: Spec
fundsSpec = describe "fund and economic consumers" $ do
  it "keeps dates, exact weights and separate snapshots for the same fund" $ do
    let day = fromGregorian 2024 2 29
    dated <- checked (etfHoldings (FundSymbolAndIsin "SYN" "US0000000001") (SnapshotOn day))
    latest <- checked (etfHoldings (FundSymbol "SYN") (LatestOffset 11))
    requestQuery (describeRequest dated) `shouldBe`
      [("symbol","SYN"),("isin","US0000000001"),("date","2024-02-29")]
    requestQuery (describeRequest latest) `shouldBe` [("symbol","SYN"),("skip","11")]
    older <- view dated "{\"symbol\":\"SYN\",\"atDate\":\"2024-02-29\",\"holdings\":[{\"cusip\":\"000000001\",\"percent\":0.1234567890123456789}]}"
    newer <- view latest "{\"symbol\":\"SYN\",\"atDate\":\"2024-03-04\",\"holdings\":[{\"cusip\":\"000000001\",\"percent\":0}]}"
    portfolioDate older `shouldBe` Just "2024-02-29"
    portfolioDate newer `shouldBe` Just "2024-03-04"
    fmap (map holdingPercent) (portfolioHoldings older) `shouldBe` Just [Just 0.1234567890123456789]
    fmap (map holdingPercent) (portfolioHoldings newer) `shouldBe` Just [Just 0]
    fmap (map holdingCusip) (portfolioHoldings newer) `shouldBe` Just [Just "000000001"]

  it "retains sparse mutual fund holdings and classifies denied access" $ do
    operation <- checked (mutualFundHoldings (FundIsin "US0000000001") Nothing)
    holdings <- view operation "{\"holdings\":[{\"isin\":\"US0000000002\",\"percent\":null,\"assetType\":\"Equity\"}]}"
    portfolioHoldings holdings `shouldBe` Just [Holding Nothing Nothing (Just "US0000000002") Nothing Nothing Nothing Nothing (Just "Equity")]
    interpretResponse operation 403 "{}" `shouldBe` Left AccessDenied

  it "discovers a country code and uses it verbatim, preserving irregular observations" $ do
    codesOperation <- checked economicCodes
    codes <- view codesOperation "[{\"code\":\"SYN.Q\",\"country\":\"SYN\",\"unit\":\"index\"}]"
    codes `shouldBe` [EconomicIndicator (Just "SYN.Q") (Just "SYN") Nothing (Just "index")]
    operation <- checked (economicSeries "SYN.Q")
    requestQuery (describeRequest operation) `shouldBe` [("code","SYN.Q")]
    series <- view operation "{\"code\":\"SYN.Q\",\"data\":[{\"date\":\"2024-02-29\",\"value\":0},{\"date\":\"2024-11-30\",\"value\":null}]}"
    series `shouldBe` EconomicSeries (Just "SYN.Q") (Just [EconomicPoint (Just "2024-02-29") (Just 0), EconomicPoint (Just "2024-11-30") Nothing])
    interpretResponse operation 429 "{}" `shouldBe` Left RateLimited
    case interpretResponse operation 200 "{\"code\":\"SYN.Q\",\"data\":[{\"value\":\"0\"}]}" of
      Left (ResponseShapeMismatch _) -> pure ()
      other -> expectationFailure (show other)

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

view :: Show a => Operation (TypedPayload a) -> Bytes.ByteString -> IO a
view operation wire = case interpretResponse operation 200 wire of
  Right (Observed result) -> pure (typedValue result)
  other -> fail (show other)
