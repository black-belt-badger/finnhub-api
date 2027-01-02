{-# LANGUAGE OverloadedStrings #-}

module ReferenceListsSpec (referenceListsSpec) where

import Control.Monad (forM_)
import qualified Data.ByteString as B
import Data.Text.Encoding (decodeUtf8')
import Finnhub
import qualified Finnhub.Client as HTTP
import Finnhub.ReferenceLists
import qualified HttpFixture as Peer
import Test.Hspec

referenceListsSpec :: Spec
referenceListsSpec = describe "guide-linked discovery" $ do
  forM_ rawCases $ \(source, path) ->
    it ("requests " ++ show source ++ " and preserves unknown data") $ Peer.tested $ do
      let server listener = Peer.serve listener $ \connection request -> do
            Peer.requestVerb request `shouldBe` "GET"
            Peer.requestPath request `shouldBe` path
            Peer.requestParameters request `shouldBe` []
            Peer.reply connection "200 OK" [] "SYN.ID"
      Peer.withPeer server $ \port -> do
        let config = HTTP.ClientConfig (HTTP.Loopback port) "test-only"
        disabled <- HTTP.withClient config $ \client -> HTTP.execute client (referenceList source)
        disabled `shouldBe` Right (Left HTTP.UnsupportedOperation)
        result <- HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock config $
          \client -> HTTP.execute client (referenceList source)
        result `shouldBe` Right (Right (Observed "SYN.ID"))
  forM_ csvCases $ \(source, path) ->
    it ("selects CSV for " ++ show source ++ " and preserves columns") $ Peer.tested $ do
      let bytes = "id,unknown\r\nSYN,\"a,\"\"b\"\"\nnewline\"\r\n"
          server listener = Peer.serve listener $ \connection request -> do
            Peer.requestVerb request `shouldBe` "GET"
            Peer.requestPath request `shouldBe` path
            Peer.requestParameters request `shouldBe` [("type", Just "csv")]
            Peer.reply connection "200 OK" [("Content-Type","text/csv")] bytes
      Peer.withPeer server $ \port -> do
        let config = HTTP.ClientConfig (HTTP.Loopback port) "test-only"
        result <- HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock config $
          \client -> HTTP.execute client (referenceCsv source)
        result `shouldBe` Right (Right (Observed [["id","unknown"], ["SYN","a,\"b\"\nnewline"]]))
  it "distinguishes empty CSV and rejects malformed CSV" $ do
    let parse = interpretResponse (referenceCsv EtfCsv) 200
    parse "" `shouldBe` Right (Observed [])
    parse "a,\"unterminated" `shouldSatisfy` either (const True) (const False)
    parse "a,\xff" `shouldSatisfy` either (const True) (const False)
  it "passes a discovered index identifier into the existing constituent builder" $ Peer.tested $ do
    let server listener = do
          Peer.serve listener $ \connection request -> do
            Peer.requestPath request `shouldBe` "/api/v1/index/list"
            Peer.reply connection "200 OK" [] "SYN.ID"
          Peer.serve listener $ \connection request -> do
            Peer.requestPath request `shouldBe` "/api/v1/index/constituents"
            Peer.requestParameters request `shouldBe` [("symbol", Just "SYN.ID")]
            Peer.reply connection "200 OK" [] "{}"
    Peer.withPeer server $ \port -> do
      let config = HTTP.ClientConfig (HTTP.Loopback port) "test-only"
      result <- HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock config $ \client -> do
        discovered <- HTTP.execute client (referenceList IndexIdentifiers)
        ticker <- case discovered of
          Right (Observed bytes) -> either (fail . show) pure (decodeUtf8' bytes)
          other -> fail (show other)
        operation <- either (fail . show) pure $
          restOperation IndicesConstituents [("symbol", QueryText ticker)]
        HTTP.execute client operation
      result `shouldBe` Right (Right Inconclusive)
  it "bounds the loopback response before parsing" $ Peer.tested $ do
    let server listener = Peer.serve listener $ \connection _ ->
          Peer.reply connection "200 OK" [] "too big"
    Peer.withPeer server $ \port -> do
      let config = HTTP.ClientConfig (HTTP.Loopback port) "test-only"
          policy = HTTP.defaultClientPolicy {HTTP.maxBodyBytes = 4}
      result <- HTTP.withLocalClient policy HTTP.systemClock config $
        \client -> HTTP.execute client (referenceCsv BondCsv)
      result `shouldBe` Right (Left HTTP.ResponseTooLarge)

rawCases :: [(ReferenceList, B.ByteString)]
rawCases =
  [ (InstitutionalIdentifiers, "/api/v1/institutional/list")
  , (IndexIdentifiers, "/api/v1/index/list")
  , (EtfIdentifiers, "/api/v1/etf/list")
  , (MutualFundIdentifiers, "/api/v1/mutual-fund/list")
  , (TranscriptSymbols, "/api/v1/stock/transcripts/symbol")
  , (PresentationSymbols, "/api/v1/stock/presentation/symbol")
  ]

csvCases :: [(CsvReferenceList, B.ByteString)]
csvCases = [(EtfCsv, "/api/v1/etf/list"), (MutualFundCsv, "/api/v1/mutual-fund/list"), (BondCsv, "/api/v1/bond/list")]
