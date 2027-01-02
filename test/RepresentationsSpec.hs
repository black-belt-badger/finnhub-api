{-# LANGUAGE OverloadedStrings #-}

module RepresentationsSpec (representationsSpec) where

import Control.Monad (forM_)
import Data.Time.Calendar (fromGregorian)
import Finnhub
import Finnhub.AlternativeData
import qualified Finnhub.Client as HTTP
import qualified HttpFixture as Peer
import Test.Hspec

representationsSpec :: Spec
representationsSpec = describe "guide-linked REST modes" $ do
  forM_ (zip [Before2021 .. Archive2024] ["before_2021","2021","2022","2023","2024"]) $
    \(archive, selector) -> it ("uses only the archive selector for " ++ show archive) $ Peer.tested $ do
      let operation = spendingArchive archive
          server listener = Peer.serve listener $ \connection request -> do
            Peer.requestVerb request `shouldBe` "GET"
            Peer.requestPath request `shouldBe` "/api/v1/stock/usa-spending"
            Peer.requestParameters request `shouldBe` [("fileId", Just selector)]
            Peer.reply connection "200 OK" [] "SYN\x00"
      Peer.withPeer server $ \port -> do
        let config = HTTP.ClientConfig (HTTP.Loopback port) "test-only"
        disabled <- HTTP.withClient config $ \client -> HTTP.execute client operation
        disabled `shouldBe` Right (Left HTTP.UnsupportedOperation)
        actual <- HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock config $
          \client -> HTTP.execute client operation
        actual `shouldBe` Right (Right (Observed "SYN\x00"))
  it "refuses redirects, truncated bodies and oversized archives" $ Peer.tested $ do
    let policy = HTTP.defaultClientPolicy {HTTP.maxBodyBytes = 4}
        verify send expected = Peer.withPeer
          (\listener -> Peer.serve listener $ \connection _ -> send connection) $ \port -> do
            actual <- HTTP.withLocalClient policy HTTP.systemClock (HTTP.ClientConfig (HTTP.Loopback port) "test-only") $
              \client -> HTTP.execute client (spendingArchive Archive2024)
            actual `shouldBe` Right (Left expected)
    verify (\peer -> Peer.reply peer "302 Found" [("Location","/other")] "")
      (HTTP.RejectedResponse (UnexpectedStatus 302))
    verify (\peer -> Peer.replyWithLength peer "200 OK" [] 4 "ab") HTTP.TransportFailure
    verify (\peer -> Peer.reply peer "200 OK" [] "12345") HTTP.ResponseTooLarge
  forM_ [(StockTick,"/api/v1/stock/tick"),(StockNbbo,"/api/v1/stock/bbo"),(BondTick,"/api/v1/bond/tick")] $
    \(route, path) -> it ("sends explicit JSON for " ++ show route) $ Peer.tested $ do
      let key = if route == BondTick then "isin" else "symbol"
          args = [(key, QueryText "SYN"), ("date", QueryDate (fromGregorian 2026 1 1))
                 , ("limit", QueryInteger 1), ("skip", QueryInteger 0)]
              ++ [("exchange", QueryText "trace") | route == BondTick]
          build format = restOperation route (args ++ [("format", QueryText format)])
          response
            | route == StockNbbo = "{\"count\":1,\"a\":[1],\"b\":[0],\"t\":[1]}"
            | otherwise = "{\"count\":1,\"p\":[0],\"t\":[1]}"
          server listener = Peer.serve listener $ \connection request -> do
            Peer.requestPath request `shouldBe` path
            lookup "format" (Peer.requestParameters request) `shouldBe` Just (Just "json")
            Peer.reply connection "200 OK" [("Content-Type","application/json")] response
      either (const True) (const False) (build "csv") `shouldBe` True
      operation <- either (fail . show) pure (build "json")
      Peer.withPeer server $ \port -> do
        actual <- HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock
          (HTTP.ClientConfig (HTTP.Loopback port) "test-only") $ \client -> HTTP.execute client operation
        case actual of
          Right (Right (Observed _)) -> pure ()
          other -> expectationFailure (show other)
