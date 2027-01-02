{-# LANGUAGE OverloadedStrings #-}

module FilingsSpec (filingsSpec) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.ByteString as Bytes
import Data.List (sort)
import Data.Time.Calendar (fromGregorian)
import Finnhub
import qualified Finnhub.Client as HTTP
import Finnhub.Filings
import qualified HttpFixture as Peer
import Test.Hspec

filingsSpec :: Spec
filingsSpec = describe "global filing requests" $ do
  it "accounts for all public contracts across the default loopback scope and its three exceptions" $ do
    let excluded = [operationId contract | contract <- supportedContracts, contract `notElem` HTTP.supportedLocalContracts]
    sort excluded `shouldBe` ["airline-price-index", "covid-19", "international-filings"]

  it "sends ordered filters and advances the documented page number until an empty result" $ Peer.tested $ do
    let opts = defaultFilingOptions
          { filingFilters = [(FilterSymbols, ["Z+1", "A/2"]), (FilterForms, ["10-Q", "8-K"])]
          , filingFromDate = Just (fromGregorian 2024 2 29)
          , filingHighlighted = Just False
          }
        expected page = object
          [ "query" .= String "cash & debt", "symbols" .= String "Z+1,A/2"
          , "forms" .= String "10-Q,8-K", "fromDate" .= String "2024-02-29"
          , "page" .= String page, "highlighted" .= False
          ]
        first = "{\"page\":1,\"count\":4,\"filings\":[{\"symbols\":[\"Z+1\",\"A/2\"]},{\"symbol\":\"B\"},{\"symbol\":\"C\",\"symbols\":[\"C\"]}]}"
        lastPage = "{\"page\":2,\"count\":4,\"filings\":[]}"
        peer listener = do
          respond listener "1" first
          respond listener "2" lastPage
        respond listener number wire = Peer.serve listener $ \connection request -> do
          Peer.assertJsonPost "/api/v1/global-filings/search" (expected number) request
          Peer.reply connection "200 OK" [] wire
    operation1 <- searchOperation opts {filingPage = Just 1}
    Peer.withPeer peer $ \port -> do
      outcome <- local HTTP.defaultClientPolicy port $ \client -> do
        firstPage <- HTTP.execute client operation1 >>= checked
        case firstPage of
          Observed page -> fmap (map filingSymbols) (searchMatches page) `shouldBe`
            Just [Just ["Z+1","A/2"], Just ["B"], Just ["C"]]
          other -> expectationFailure (show other)
        next <- checked (nextFilingPage 1 0 firstPage)
        next `shouldBe` Just 2
        nextFilingPage 2 3 firstPage `shouldBe` Left UnexpectedPage
        operation2 <- searchOperation opts {filingPage = next}
        secondPage <- HTTP.execute client operation2 >>= checked
        nextFilingPage 2 3 secondPage `shouldBe` Right Nothing
      outcome `shouldBe` Right ()

  it "rejects disagreeing aliases, scalar symbols lists and non-text elements over HTTP" $ Peer.tested $ do
    operation <- searchOperation defaultFilingOptions
    let badRows =
          [ "{\"filings\":[{\"symbol\":\"B\",\"symbols\":[\"A\"]}]}"
          , "{\"filings\":[{\"symbols\":\"A\"}]}"
          , "{\"filings\":[{\"symbols\":[\"A\",3]}]}"
          , "{\"filings\":[{\"symbol\":null}]}"
          ]
        peer listener = forM_ badRows $ \wire -> Peer.serve listener $ \connection _ ->
          Peer.reply connection "200 OK" [] wire
    Peer.withPeer peer $ \port -> do
      result <- local HTTP.defaultClientPolicy port $ \client -> forM_ badRows $ \_ -> do
        rejected <- HTTP.execute client operation
        case rejected of
          Left (HTTP.RejectedResponse (ResponseShapeMismatch _)) -> pure ()
          other -> expectationFailure (show other)
      result `shouldBe` Right ()

  it "posts excerpts query with an opaque filing ID" $ Peer.tested $ do
    let body = object ["query" .= String "net cash", "filingId" .= String "sample/+1"]
        peer listener = Peer.serve listener $ \connection request -> do
          Peer.assertJsonPost "/api/v1/global-filings/search-in-filing" body request
          Peer.reply connection "200 OK" [] "{\"documents\":[{\"documentId\":\"doc/+1\",\"title\":\"Synthetic\"}]}"
    operation <- checked (searchInFiling "net cash" "sample/+1")
    Peer.withPeer peer $ \port -> do
      outcome <- local HTTP.defaultClientPolicy port (\client -> HTTP.execute client operation)
      case outcome of
        Right (Right (Observed payload)) -> restPayloadJSON payload `shouldBe`
          object ["documents" .= [object ["documentId" .= String "doc/+1", "title" .= String "Synthetic"]]]
        other -> expectationFailure (show other)

  it "does not retry either POST after a disconnect or a retryable status" $ Peer.tested $ do
    search <- searchOperation defaultFilingOptions
    excerpt <- checked (searchInFiling "cash & debt" "sample")
    let policy = HTTP.defaultClientPolicy {HTTP.maxRetries = 1, HTTP.retryDelayMicros = 1000}
        verify op answer expected = do
          let peer listener = do
                Peer.serve listener answer
                -- If retried, return a successful HTTP response so the assertion detects it.
                Peer.serve listener $ \connection _ -> Peer.reply connection "200 OK" [] "{}"
          Peer.withPeer peer $ \port ->
            local policy port (\client -> HTTP.execute client op)
              >>= flip shouldBe (Right (Left expected))
        disconnected _ _ = pure ()
        unavailable conn _ = Peer.reply conn "503 Service Unavailable" [] ""
    verify search disconnected HTTP.TransportFailure
    verify excerpt disconnected HTTP.TransportFailure
    verify search unavailable (HTTP.RejectedResponse (ServiceFailure 503))
    verify excerpt unavailable (HTTP.RejectedResponse (ServiceFailure 503))

  it "downloads exact bytes and distinguishes complete error envelopes from documents" $ Peer.tested $ do
    op <- downloadFiling <$> checked (documentId "doc/+1")
    let binary = Bytes.pack [0, 255, 13, 10, 128]
        strict = "{\"error\":{\"code\":\"SYNTH\",\"message\":\"unavailable\"}}"
        structured = ProviderFailure (object ["error" .= object ["code" .= String "SYNTH", "message" .= String "unavailable"]])
        fixtures =
          [ (binary, Right (Observed binary))
          , (strict, Left (HTTP.RejectedResponse structured))
          , ("{\"error\":\"x\",\"title\":\"document\"}", Right (Observed "{\"error\":\"x\",\"title\":\"document\"}"))
          , ("{\"error\":\"x\",\"error\":\"y\"}", Right (Observed "{\"error\":\"x\",\"error\":\"y\"}"))
          ]
        peer listener = forM_ fixtures $ \(bytes, _) -> Peer.serve listener $ \connection request -> do
          checkDownload request
          Peer.reply connection "200 OK" [] bytes
    Peer.withPeer peer $ \port -> do
      result <- local HTTP.defaultClientPolicy port $ \client -> forM_ fixtures $ \(_, expected) ->
        HTTP.execute client op >>= flip shouldBe expected
      result `shouldBe` Right ()

  it "rejects partial, truncated, oversized, delayed and redirected downloads" $ Peer.tested $ do
    op <- downloadFiling <$> checked (documentId "doc/+1")
    let policy = HTTP.defaultClientPolicy {HTTP.maxBodyBytes = 4, HTTP.executionTimeoutMicros = 500000}
        verify respond expected = Peer.withPeer (\listener -> do
            Peer.serve listener $ \connection request -> checkDownload request >> respond connection
            Peer.serve listener $ \connection _ -> Peer.reply connection "200 OK" [] "ok")
          $ \port -> local policy port (\client -> HTTP.execute client op) >>= flip shouldBe (Right (Left expected))
    verify (\conn -> Peer.reply conn "206 Partial Content" [("Content-Range", "bytes 0-5/10")] "part00")
      (HTTP.RejectedResponse (UnexpectedStatus 206))
    verify (\conn -> Peer.replyWithLength conn "200 OK" [] 4 "ab") HTTP.TransportFailure
    verify (\conn -> Peer.reply conn "200 OK" [] "12345") HTTP.ResponseTooLarge
    verify (\conn -> Peer.replyWithLength conn "200 OK" [] 4 "ab" >> threadDelay 2000000) HTTP.RequestTimedOut
    verify (\conn -> Peer.reply conn "302 Found" [("Location", "/next")] "") (HTTP.RejectedResponse (UnexpectedStatus 302))

  it "requires a separate local opt-in for international filings" $ Peer.tested $ do
    op <- checked (restOperation InternationalFilings [("symbol", QueryText "SYN")])
    let peer listener = Peer.serve listener $ \connection request -> do
          Peer.requestVerb request `shouldBe` "GET"
          Peer.requestPath request `shouldBe` "/api/v1/stock/international-filings"
          Peer.requestParameters request `shouldBe` [("symbol", Just "SYN")]
          Peer.reply connection "200 OK" [] "[]"
        approved = HTTP.withApprovedInternationalFilingsClient HTTP.defaultClientPolicy HTTP.systemClock
    HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock
      (HTTP.ClientConfig HTTP.FinnhubHTTPS "test-only") (\_ -> pure ()) >>= flip shouldBe (Left HTTP.InvalidConfiguration)
    approved (HTTP.ClientConfig HTTP.FinnhubHTTPS "test-only") (\_ -> pure ()) >>= flip shouldBe (Left HTTP.InvalidConfiguration)
    Peer.withPeer peer $ \port -> do
      local HTTP.defaultClientPolicy port (\client -> HTTP.execute client op)
        >>= flip shouldBe (Right (Left HTTP.UnsupportedOperation))
      approved (config port) (\client -> HTTP.execute client op) >>= \result -> case result of
        Right (Right (ExplicitNoData payload)) -> restPayloadJSON payload `shouldBe` Array mempty
        other -> expectationFailure (show other)
  where
    searchOperation options = searchFilings <$> checked (filingSearch "cash & debt" options)

checkDownload :: Peer.Captured -> Expectation
checkDownload request = do
  Peer.requestVerb request `shouldBe` "GET"
  Peer.requestPath request `shouldBe` "/api/v1/global-filings/download"
  Peer.requestParameters request `shouldBe` [("documentId", Just "doc/+1")]
  lookup "x-finnhub-token" (Peer.requestHeaders request) `shouldBe` Just "test-only"

config :: Int -> HTTP.ClientConfig
config port = HTTP.ClientConfig (HTTP.Loopback port) "test-only"

local :: HTTP.ClientPolicy -> Int -> (HTTP.Client -> IO a) -> IO (Either HTTP.ClientError a)
local policy port = HTTP.withLocalClient policy HTTP.systemClock (config port)

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure
