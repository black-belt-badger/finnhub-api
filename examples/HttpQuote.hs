{-# LANGUAGE OverloadedStrings #-}

-- | Run with cabal run finnhub-http-example. The peer binds to loopback.
module Main (main) where

import Control.Concurrent
  ( forkFinally, killThread, newEmptyMVar, putMVar, takeMVar, threadDelay )
import Control.Exception (AsyncException (ThreadKilled), bracket, fromException)
import Control.Monad (forM_, replicateM_, unless)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Char8
import Data.Char (toLower)
import Data.List (sort)
import Data.Time.Calendar (fromGregorian)
import Data.Time.Clock (UTCTime (..))
import Data.IORef (IORef, atomicModifyIORef', modifyIORef', newIORef, readIORef, writeIORef)
import Finnhub
import Finnhub.Client
import Network.Socket
import qualified Network.Socket.ByteString as Socket
import System.Timeout (timeout)

main :: IO ()
main = do
  result <- timeout 15000000 (quoteRoundTrip >> initialGetRoundTrips >> policyRoundTrips)
  unless (result == Just ()) (fail "The local quote example timed out")
  putStrLn "PASS local quote, 28 GET wire cases and HTTP policy"

quoteRoundTrip :: IO ()
quoteRoundTrip = do
  let replies = [("200 OK", "", "{\"c\":0}"), ("200 OK", "", "{}"),
        ("401 Unauthorized", "", "bad"), ("429 Too Many Requests", "", "bad"),
        ("302 Found", "Location: /redirected\r\n", "bad")]
  ticker <- either (fail . show) pure (symbol "SYNTH")
  requests <- withReplies replies $ \port -> do
    result <- withClient (ClientConfig (Loopback port) "test-only") $ \client -> do
      let fetch = execute client (stockQuote ticker)
      first <- fetch
      case first of
        Right (Observed quote) -> assert (quoteCurrentPrice quote == 0) "zero quote"
        _ -> fail ("expected an observed quote, got " ++ show first)
      fetch >>= \value -> assert (value == Right Inconclusive) "empty quote"
      fetch >>= \value -> assert (value == Left (RejectedResponse AuthenticationFailed)) "401"
      fetch >>= \value -> assert (value == Left (RejectedResponse RateLimited)) "429"
      fetch >>= \value -> assert (value == Left (RejectedResponse (UnexpectedStatus 302))) "redirect"
    assert (result == Right ()) "client construction"
  assertTargets (replicate 5 "/api/v1/quote?symbol=SYNTH") requests
  invalid <- withClient (ClientConfig (Loopback 1) (Bytes.pack [13, 10])) (const (pure ()))
  assert (invalid == Left InvalidConfiguration) "invalid token"
  let malformed listener = bracket (fst <$> accept listener) close $ \peer -> do
        _ <- readHeaders peer Bytes.empty
        Socket.sendAll peer "broken response with test-only\r\n"
  withServer malformed $ \port -> do
    failure <- withClient (ClientConfig (Loopback port) "test-only") $ \client ->
      execute client (stockQuote ticker)
    assert (failure == Right (Left TransportFailure)) "redacted transport failure"
-- Each route and query below is a literal independent of the client renderer.
initialGetRoundTrips :: IO ()
initialGetRoundTrips = do
  ticker <- checked (symbol "SYNTH")
  let cases =
        [ get FdaCommitteeMeetingCalendar [] "/fda-advisory-committee-calendar"
        , get StockLobbying range "/stock/lobbying?symbol=SYNTH&from=2024-02-29&to=2024-03-01"
        , get StockUsaSpending range "/stock/usa-spending?symbol=SYNTH&from=2024-02-29&to=2024-03-01"
        , get StockUsptoPatent range "/stock/uspto-patent?symbol=SYNTH&from=2024-02-29&to=2024-03-01"
        , get StockVisaApplication range "/stock/visa-application?symbol=SYNTH&from=2024-02-29&to=2024-03-01"
        , get CryptoExchanges [] "/crypto/exchange"
        , get CryptoSymbols exchange "/crypto/symbol?exchange=US"
        , get Country [] "/country"
        , get ForexExchanges [] "/forex/exchange"
        , get ForexSymbols exchange "/forex/symbol?exchange=US"
        , get EarningsCalendar (sym ++ [("international", QueryBoolean False)]) "/calendar/earnings?symbol=SYNTH&international=false"
        , get CompanyEarnings sym "/stock/earnings?symbol=SYNTH"
        , get RecommendationTrends sym "/stock/recommendation?symbol=SYNTH"
        , get IpoCalendar dates "/calendar/ipo?from=2024-02-29&to=2024-03-01"
        , get CompanyNews range "/company-news?symbol=SYNTH&from=2024-02-29&to=2024-03-01"
        , get MarketNews [("category", QueryText "general")] "/news?category=general"
        , get SymbolSearch ([("q", QueryText "A +/%é")] ++ exchange) "/search?q=A%20%2B%2F%25%C3%A9&exchange=US"
        , get Filings sym "/stock/filings?symbol=SYNTH"
        , get FinancialsReported sym "/stock/financials-reported?symbol=SYNTH"
        , get InsiderSentiment range "/stock/insider-sentiment?symbol=SYNTH&from=2024-02-29&to=2024-03-01"
        , get InsiderTransactions [("symbol", QueryText "")] "/stock/insider-transactions?symbol="
        , get MarketHoliday exchange "/stock/market-holiday?exchange=US"
        , get MarketStatus exchange "/stock/market-status?exchange=US"
        , get CompanyBasicFinancials (sym ++ [("metric", QueryText "all")]) "/stock/metric?symbol=SYNTH&metric=all"
        , get CompanyPeers sym "/stock/peers?symbol=SYNTH"
        , get StockSymbols exchange "/stock/symbol?exchange=US"
        ]
  built <- traverse (\(create, target) -> do operation <- checked create; pure (operation, target)) cases
  let profile = companyProfile (BySymbol ticker)
  let quote = stockQuote ticker
      targets = "/quote?symbol=SYNTH" : "/stock/profile2?symbol=SYNTH" : map snd built
      identifiers = map operationId (supportedHttpContracts)
      covered = map (operationId . requestContract) (describeRequest quote : describeRequest profile :
                  map (describeRequest . fst) built)
      initial = [ operationId contract | contract <- supportedContracts
                 , method contract == GET, lifecycle contract == Listed
                 , access contract `elem` [FreeWithinLimits, AccessUnconfirmed] ]
  assert (length targets == 28 && sort identifiers == sort covered && sort identifiers == sort initial) "initial GET inventory"
  requests <- withReplies (replicate (length targets) ("200 OK", "", "{}")) $ \port -> do
    result <- withClient (ClientConfig (Loopback port) "test-only") $ \client -> do
      verifyPure client quote
      verifyPure client profile
      forM_ built (verifyPure client . fst)
      outside <- checked (restOperation Covid19 [])
      post <- checked (aiChat [ChatMessage "user" "example"] Nothing)
      indicator <- checked (technicalIndicatorWithOptions
        [("symbol", QueryText "SYNTH"), ("resolution", QueryText "5"),
         ("from", QueryInteger 0), ("to", QueryInteger 600), ("indicator", QueryText "sma")]
        [("ToKeN", "prohibited")])
      execute client outside >>= \value -> assert (value == Left UnsupportedOperation) "outside menu"
      execute client post >>= \value -> assert (value == Left UnsupportedOperation) "unsupported POST"
      execute client indicator >>= \value -> assert (value == Left ReservedTokenQuery) "reserved token"
    assert (result == Right ()) "client construction"
  assertTargets (map ("/api/v1" <>) targets) requests
  where
    checked :: Show e => Either e a -> IO a
    checked = either (fail . show) pure
    get route args target = (restOperation route args, target)
    sym = [("symbol", QueryText "SYNTH")]
    exchange = [("exchange", QueryText "US")]
    range = sym ++ dates
    dates = [("from", QueryDate (fromGregorian 2024 2 29)), ("to", QueryDate (fromGregorian 2024 3 1))]
    verifyPure :: Eq a => Client -> Operation a -> IO ()
    verifyPure client operation = do
      result <- execute client operation
      assert (result == either (Left . RejectedResponse) Right (interpretResponse operation 200 "{}"))
        ("response classification for " ++ show (operationId (requestContract (describeRequest operation))))

policyRoundTrips :: IO ()
policyRoundTrips = do
  ticker <- either (fail . show) pure (symbol "SYNTH")
  let operation = stockQuote ticker
      config port = ClientConfig (Loopback port) "test-only"
      observed client = execute client operation >>= checkQuote
      checkQuote value = case value of
        Right (Observed quote) -> assert (quoteCurrentPrice quote == 0) "zero quote under policy"
        other -> fail ("expected quote under policy, got " ++ show other)
      ok = ("200 OK", "", "{\"c\":0}")
      rateLimited = "429 Too Many Requests"
      base = defaultClientPolicy
      retrying = base { maxRetries = 1 }
      withPolicy policy clock port use = do
        result <- withClientPolicy policy clock (config port) use
        assert (result == Right ()) "client policy configuration"
  (clock, elapsed, sleeps) <- advancingClock
  burst <- withReplies (replicate 61 ok) $ \port -> withPolicy base clock port $ \client ->
    replicateM_ 61 (observed client)
  assert (length burst == 61) "Free quota request count"
  readIORef sleeps >>= \delays -> assert (reverse delays == [1000000, 59000000]) "burst and minute limits"
  readIORef elapsed >>= \now -> assert (now == 60000000) "Free quota deadline"

  -- Cancel one waiter while another uses a permit, then prove a third can run.
  now <- newIORef 0
  entered <- newEmptyMVar
  leaveWait <- newEmptyMVar
  stopped <- newEmptyMVar
  let paused = Clock (readIORef now) (pure fixtureTime) $ \delay ->
        putMVar entered delay >> takeMVar leaveWait
  receipt <- withReplies (replicate 3 ok) $ \port ->
    withPolicy (base { callsPerMinute = 1 }) paused port $ \client -> do
      observed client
      bracket (forkFinally (execute client operation) (putMVar stopped)) killThread $ \waiting -> do
        delay <- takeMVar entered
        assert (delay == 60000000) "concurrent waiter respects minute budget"
        writeIORef now 60000000
        observed client
        killThread waiting
        end <- takeMVar stopped
        case end of
          Left raised -> assert (fromException raised == Just ThreadKilled) "waiter cancelled"
          Right _ -> fail "waiter dispatched before a permit"
      writeIORef now 120000000
      observed client
  assert (length receipt == 3) "cancellation didn't dispatch an extra request"

  forM_ [("2", 2000000), ("Fri, 01 Jan 2027 00:00:03 GMT", 3000000)] $ \(header, expected) -> do
    (retryClock, _, waited) <- advancingClock
    attempts <- withReplies [(rateLimited, "Retry-After: " <> header <> "\r\n", "ignored"), ok] $ \port ->
      withPolicy retrying retryClock port observed
    assert (length attempts == 2) "Retry-After followed by success"
    readIORef waited >>= \delays -> assert (delays == [expected]) "Retry-After wait"
  (retryClock, _, waited) <- advancingClock
  exhausted <- withReplies [(rateLimited, "", "ignored"), ("503 Unavailable", "", "ignored")] $ \port ->
    withPolicy retrying retryClock port $ \client -> execute client operation >>= \value ->
      assert (value == Left (RejectedResponse (ServiceFailure 503))) "final status after retry"
  assert (length exhausted == 2) "retry cap"
  readIORef waited >>= \delays -> assert (delays == [250000]) "fallback delay"
  deferred <- withReplies [(rateLimited, "Retry-After: 6\r\n", "")] $ \port ->
    withPolicy retrying systemClock port $ \client -> execute client operation >>= \value ->
      assert (value == Left (RejectedResponse RateLimited)) "Retry-After above the cap"
  assert (length deferred == 1) "no premature retry"

  dropped <- withReplies [("", "", ""), ok] $ \port ->
    withPolicy retrying systemClock port observed
  assert (length dropped == 2) "transient closed connection retried"
  let slow listener = bracket (fst <$> accept listener) close $ \peer ->
        readHeaders peer Bytes.empty >> threadDelay 5000000
      expectError policy expected port = withPolicy policy systemClock port $ \client ->
        execute client operation >>= \value -> assert (value == Left expected) "bounded failure"
  withServer slow (expectError (base { responseTimeoutMicros = 100000 }) RequestTimedOut)
  withServer slow (expectError (base { executionTimeoutMicros = 100000 }) RequestTimedOut)
  _ <- withReplies [ok] (expectError (base { maxBodyBytes = 4 }) ResponseTooLarge)
  _ <- withReplies [ok] $ \port ->
    withPolicy (base { maxBodyBytes = 7 }) systemClock port observed
  _ <- withReplies [("200 OK", "", "{\"error\":\"echo test-only\"}")] $ \port ->
    withPolicy base systemClock port $ \client -> do
      value <- execute client operation
      case value of
        Left (RejectedResponse (ProviderFailure _)) ->
          assert (not ("test-only" `Bytes.isInfixOf` Char8.pack (show value))) "redacted response error"
        _ -> fail "expected a provider error"
  pure ()

fixtureTime :: UTCTime
fixtureTime = UTCTime (fromGregorian 2027 1 1) 0

advancingClock :: IO (Clock, IORef Integer, IORef [Int])
advancingClock = do
  elapsed <- newIORef 0
  slept <- newIORef []
  let sleep delay = do
        atomicModifyIORef' elapsed (\now -> (now + toInteger delay, ()))
        modifyIORef' slept (delay :)
  pure (Clock (readIORef elapsed) (pure fixtureTime) sleep, elapsed, slept)

type Reply = (Bytes.ByteString, Bytes.ByteString, Bytes.ByteString)

withReplies :: [Reply] -> (Int -> IO ()) -> IO [Bytes.ByteString]
withReplies replies use = do
  captured <- newIORef []
  let serve listener (status, headers, body) =
        bracket (fst <$> accept listener) close $ \peer -> do
          request <- readHeaders peer Bytes.empty
          modifyIORef' captured (request :)
          unless (Bytes.null status) $ Socket.sendAll peer ("HTTP/1.1 " <> status <> "\r\n" <> headers <>
            "Connection: close\r\nContent-Length: " <> Char8.pack (show (Bytes.length body)) <>
            "\r\n\r\n" <> body)
  withServer (\listener -> mapM_ (serve listener) replies) use
  reverse <$> readIORef captured

assertTargets :: [Bytes.ByteString] -> [Bytes.ByteString] -> IO ()
assertTargets targets received = do
  assert (length targets == length received) "request count"
  forM_ (zip targets received) $ \(expected, request) ->
    case map (Char8.takeWhile (/= '\r')) (Char8.lines request) of
      target : headers -> do
        assert (target == "GET " <> expected <> " HTTP/1.1")
          ("request target mismatch. Expected " ++ show expected ++ ", received " ++ show target)
        assert (filter (Bytes.isPrefixOf "x-finnhub-token:") (map (Char8.map toLower) headers)
                 == ["x-finnhub-token: test-only"]) "header token"
      [] -> fail "empty request"

withServer :: (Socket -> IO ()) -> (Int -> IO a) -> IO a
withServer serve use = bracket (socket AF_INET Stream defaultProtocol) close $ \listener -> do
  bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen listener 8
  port <- socketPort listener
  bracket (forkFinally (serve listener) (const (pure ()))) killThread $ \_ ->
    use (fromIntegral port)

readHeaders :: Socket -> Bytes.ByteString -> IO Bytes.ByteString
readHeaders peer received
  | "\r\n\r\n" `Bytes.isInfixOf` received = pure received
  | Bytes.length received >= 8192 = fail "request headers exceeded the fixture limit"
  | otherwise = do
      chunk <- Socket.recv peer 4096
      if Bytes.null chunk then fail "connection closed before request headers"
        else readHeaders peer (received <> chunk)

assert :: Bool -> String -> IO ()
assert ok label = unless ok (fail label)
