{-# LANGUAGE OverloadedStrings #-}

module PricesSpec (pricesSpec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (cancel, waitCatch, withAsync)
import Data.Either (isLeft)
import Data.Time.Calendar (fromGregorian)
import Finnhub (Response (..), describeRequest, interpretResponse, requestQuery)
import qualified Finnhub.Client as HTTP
import Finnhub.Prices
import Finnhub.Typed (typedValue)
import qualified HttpFixture as Peer
import Test.Hspec

pricesSpec :: Spec
pricesSpec = describe "typed historical prices" $ do
  it "keeps exact candle values and missing columns" $ do
    operation <- either (fail . show) pure (candles Forex "SYN/TH" Daily 0 600)
    lookup "resolution" (requestQuery (describeRequest operation)) `shouldBe` Just "D"
    case interpretResponse operation 200 "{\"t\":[0],\"c\":[123456789.123456789],\"v\":[0]}" of
      Right (Observed payload) -> typedValue payload `shouldBe` [Bar 0 Nothing Nothing Nothing (Just 123456789.123456789) (Just 0)]
      result -> expectationFailure (show result)
    case interpretResponse operation 200 "{\"s\":\"no_data\"}" of
      Right (ExplicitNoData payload) -> typedValue payload `shouldBe` []
      result -> expectationFailure (show result)

  it "advances, stops, and rejects repeated or inconsistent pages" $ do
    let request = PageRequest (fromGregorian 2026 2 13) 2 0
        first = TickPage (Just 0) (Just 2) (Just 3) ["a","b" :: String]
        second = TickPage (Just 2) (Just 1) (Just 3) ["c"]
        next = request {pageOffset = 2}
    nextPage request Nothing first `shouldBe` Right (Just next)
    nextPage next (Just first) second `shouldBe` Right Nothing
    nextPage next (Just first) first {reportedOffset = Just 2} `shouldBe` Left RepeatedPage
    nextPage next (Just first) first `shouldBe` Left UnexpectedOffset

  it "cancels a tick request waiting for its response" $ Peer.tested $ do
    captured <- newEmptyMVar
    hold <- newEmptyMVar
    operation <- either (fail . show) pure (stockTicks "SYN" (PageRequest (fromGregorian 2026 2 13) 25 0))
    let peer listener = Peer.serve listener $ \_ request -> do
          lookup "skip" (Peer.requestParameters request) `shouldBe` Just (Just "0")
          putMVar captured ()
          takeMVar hold
    Peer.withPeer peer $ \port -> do
      result <- HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock
        (HTTP.ClientConfig (HTTP.Loopback port) "test-only") $ \client ->
          withAsync (HTTP.execute client operation) $ \pending -> do
            takeMVar captured
            cancel pending
            waitCatch pending >>= flip shouldSatisfy isLeft
      result `shouldBe` Right ()
