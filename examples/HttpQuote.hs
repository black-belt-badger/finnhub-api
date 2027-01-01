{-# LANGUAGE OverloadedStrings #-}

-- | Run with cabal run finnhub-http-example. The peer binds to loopback.
module Main (main) where

import Control.Concurrent (forkFinally, killThread)
import Control.Exception (bracket)
import Control.Monad (unless)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Char8
import Data.Char (toLower)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Finnhub
import Finnhub.Client
import Network.Socket
import qualified Network.Socket.ByteString as Socket
import System.Timeout (timeout)

main :: IO ()
main = do
  result <- timeout 10000000 quoteRoundTrip
  unless (result == Just ()) (fail "The local quote example timed out")
  putStrLn "PASS local quote round trip"

quoteRoundTrip :: IO ()
quoteRoundTrip = do
  captured <- newIORef []
  let replies = [("200 OK", "", "{\"c\":0}"), ("200 OK", "", "{}"),
        ("401 Unauthorized", "", "bad"), ("429 Too Many Requests", "", "bad"),
        ("302 Found", "Location: /redirected\r\n", "bad")]
      acceptRequests listener = mapM_ (serve listener) replies
      serve listener (status, headers, body) =
        bracket (fst <$> accept listener) close $ \peer -> do
          request <- readHeaders peer Bytes.empty
          modifyIORef' captured (\xs -> xs ++ [request])
          Socket.sendAll peer ("HTTP/1.1 " <> status <> "\r\n" <> headers <>
            "Connection: close\r\nContent-Length: " <> Char8.pack (show (Bytes.length body)) <>
            "\r\n\r\n" <> body)
  ticker <- either (fail . show) pure (symbol "SYNTH")
  withServer acceptRequests $ \port -> do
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
  requests <- readIORef captured
  assert (length requests == 5 && all isQuote requests) "wire requests"
  invalid <- withClient (ClientConfig (Loopback 1) (Bytes.pack [13, 10])) (const (pure ()))
  assert (invalid == Left InvalidConfiguration) "invalid token"
  let malformed listener = bracket (fst <$> accept listener) close $ \peer -> do
        _ <- readHeaders peer Bytes.empty
        Socket.sendAll peer "broken response with test-only\r\n"
  withServer malformed $ \port -> do
    failure <- withClient (ClientConfig (Loopback port) "test-only") $ \client ->
      execute client (stockQuote ticker)
    assert (failure == Right (Left TransportFailure)) "redacted transport failure"
  where
    isQuote request = case map (Char8.takeWhile (/= '\r')) (Char8.lines request) of
      target : headers ->
        target == "GET /api/v1/quote?symbol=SYNTH HTTP/1.1"
          && filter (Bytes.isPrefixOf "x-finnhub-token:") (map (Char8.map toLower) headers)
             == ["x-finnhub-token: test-only"]
      [] -> False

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
