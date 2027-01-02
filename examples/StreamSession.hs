{-# LANGUAGE OverloadedStrings #-}

-- | Offline consumer and loopback session checks.
module Main (main) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (cancel, link, withAsync)
import Control.Exception (bracket, try)
import Control.Monad (forM_, replicateM_, unless, void)
import Data.Aeson (Value, eitherDecodeStrict', object, (.=))
import Data.ByteString (ByteString)
import qualified Data.Text as Text
import Finnhub.Stream
import Finnhub.Stream.Session
import Network.Socket
import qualified Network.WebSockets as WS
import System.Timeout (timeout)

main :: IO ()
main = do
  result <- timeout 15000000 (reconnectExample >> limitsExample >> cancellationExample >> exhaustionExample >> mixedExample)
  assert (result == Just ()) "loopback session checks timed out"
  putStrLn "PASS loopback WebSocket trades, news, releases, reconnection, backpressure and shutdown"

reconnectExample :: IO ()
reconnectExample = do
  manager <- newSessionManager
  a <- checked (tradeSubscription "SYN.A")
  b <- checked (tradeSubscription "SYN.B")
  closed <- newEmptyMVar
  let server listener = do
        serve listener $ \conn -> expectCommand conn (Subscribe a)
        -- The first socket closes during subscription. Reconnection sends
        -- the full desired set, including the first subscription.
        serve listener $ \conn -> do
          expectCommand conn (Subscribe a)
          expectCommand conn (Subscribe b)
          WS.sendTextData conn ("{\"type\":\"trade\",\"data\":[{\"s\":\"SYN.A\",\"p\":0,\"v\":0,\"t\":1},{\"s\":\"SYN.B\",\"p\":4,\"v\":2,\"t\":2},{\"s\":\"UNREQUESTED\",\"p\":5,\"v\":1,\"t\":3}]}" :: ByteString)
          expectCommand conn (Unsubscribe a)
          -- The removed symbol can still arrive. The retained B is delivered.
          WS.sendTextData conn ("{\"type\":\"trade\",\"data\":[{\"s\":\"SYN.A\",\"p\":9,\"v\":1,\"t\":4},{\"s\":\"SYN.B\",\"p\":4,\"v\":2,\"t\":5}]}" :: ByteString)
          -- More frames than the capacity-one queue. Draining the receiver
          -- must recover all frames in order.
          WS.sendTextData conn ("{\"type\":\"trade\",\"data\":[]}" :: ByteString)
          WS.sendTextData conn ("{\"type\":\"ping\"}" :: ByteString)
          WS.sendTextData conn ("bad synthetic frame" :: ByteString)
          WS.sendTextData conn ("{\"type\":\"error\",\"msg\":\"echo test+only\"}" :: ByteString)
          expectClose conn
          putMVar closed ()
  withPeer server $ \port -> do
    let config = (localConfig port) {queueCapacity = 1}
    checkedAction $ withSession manager config $ \session -> do
      sameKey <- withSession manager config (const (pure ()))
      assert (sameKey == Left KeyAlreadyInUse) "one session per key"
      quiet <- tryReadDelivery session
      assert (quiet == Nothing) "quiet connection"
      expectChange True (subscribe session a)
      expectChange False (subscribe session a)
      expectChange True (subscribe session b)
      expectTrades session ["SYN.A", "SYN.B"]
      expectChange True (unsubscribe session a)
      expectChange False (unsubscribe session a)
      expectTrades session ["SYN.B"]
      expectTrades session []
      readDelivery session >>= \item -> assert (item == Right (StreamData Heartbeat)) "heartbeat"
      readDelivery session >>= \item -> assert (item == Right (MalformedFrame InvalidFrameJSON)) "malformed frame"
      readDelivery session >>= \item -> assert (item == Right (StreamData (ProviderStreamError Nothing))) "redacted error"
    takeMVar closed

limitsExample :: IO ()
limitsExample = do
  manager <- newSessionManager
  withPeer (const (pure ())) $ \port ->
    checkedAction $ withSession manager (localConfig port) $ \session -> do
      targets <- traverse (checked . tradeSubscription . Text.pack . ("SYN" ++) . show) [1..51 :: Int]
      forM_ (take 50 targets) (expectChange True . subscribe session)
      result <- subscribe session (targets !! 50)
      assert (result == Left SubscriptionLimitReached) "configured Free allowance"

cancellationExample :: IO ()
cancellationExample = do
  manager <- newSessionManager
  accepted <- newEmptyMVar
  closed <- newEmptyMVar
  withPeer (\listener -> serve listener $ \conn -> do
    WS.sendTextData conn ("{\"type\":\"ping\"}" :: ByteString)
    expectClose conn
    putMVar closed ()) $ \port -> do
      let config = localConfig port
          consume session = do
            heartbeat <- readDelivery session
            assert (heartbeat == Right (StreamData Heartbeat)) "cancellation handshake"
            putMVar accepted ()
            void (readDelivery session)
      withAsync (withSession manager config consume) $ \consumer -> do
        takeMVar accepted
        cancel consumer
      takeMVar closed
      checkedAction (withSession manager config (const (pure ())))

exhaustionExample :: IO ()
exhaustionExample = do
  manager <- newSessionManager
  withPeer (\listener -> replicateM_ 2 (serve listener (const (pure ())))) $ \port ->
    checkedAction $ withSession manager ((localConfig port) {reconnectAttempts = 1}) $ \session -> do
      final <- readDelivery session
      assert (final == Left ReconnectLimitReached) "bounded reconnect attempts"

mixedExample :: IO ()
mixedExample = do
  manager <- newSessionManager
  trades <- checked (tradeSubscription "SYN")
  news <- checked (newsSubscription "SYN")
  press <- checked (pressReleaseSubscription "SYN")
  closed <- newEmptyMVar
  aliasRead <- newEmptyMVar
  let tradeWire = "{\"type\":\"trade\",\"data\":[{\"s\":\"SYN\",\"p\":0,\"t\":3,\"v\":0}]}" :: ByteString
      newsWire = "{\"type\":\"news\",\"data\":[{\"urlId\":11,\"related\":\"OTHER, SYN\"}]}" :: ByteString
      pressWire = "{\"type\":\"pr\",\"data\":[{\"symbol\":\"SYN,OTHER\"}]}" :: ByteString
      aliasWire = "{\"type\":\"news\",\"data\":[{\"symbol\":\"SYN\",\"fullText\":\"https://example.invalid/release\"}]}" :: ByteString
      server listener = do
        serve listener $ \conn -> do
          mapM_ (expectWire conn "SYN") ["subscribe", "subscribe-news", "subscribe-pr"]
          mapM_ (WS.sendTextData conn) [tradeWire, newsWire, pressWire]
          WS.sendTextData conn ("{\"type\":\"news\",\"data\":[{\"headline\":\"ambiguous\"}]}" :: ByteString)
          WS.sendTextData conn ("{\"type\":\"pr\",\"data\":[{\"datetime\":\"wrong\"}]}" :: ByteString)
          expectWire conn "SYN" "unsubscribe-news"
          mapM_ (WS.sendTextData conn) [newsWire, aliasWire]
          takeMVar aliasRead
        serve listener $ \conn -> do
          mapM_ (expectWire conn "SYN") ["subscribe", "subscribe-pr"]
          mapM_ (WS.sendTextData conn) [newsWire, tradeWire, pressWire]
          expectWire conn "SYN" "unsubscribe-pr"
          WS.sendTextData conn ("{\"type\":\"ping\"}" :: ByteString)
          expectClose conn
          putMVar closed ()
      expectPress session linkUrl = do
        result <- readDelivery session
        case result of
          Right (StreamData (PressReleaseBatch [row])) ->
            assert (pressFullTextUrl row == linkUrl && pressHeadline row == Nothing) "press metadata"
          _ -> fail "expected a press release"
  withPeer server $ \port -> do
    checkedAction $ withSession manager (localConfig port) $ \session -> do
      forM_ [trades, news, press] (expectChange True . subscribe session)
      expectTrades session ["SYN"]
      item <- readDelivery session
      case item of
        Right (StreamData (NewsBatch [row])) -> assert (newsUrlId row == Just 11) "news ID"
        _ -> fail "expected news delivery"
      expectPress session Nothing
      readDelivery session >>= \value -> assert (value == Right (StreamData AmbiguousNews)) "ambiguous news tag"
      readDelivery session >>= \value -> assert (value == Right (MalformedFrame InvalidFrameShape)) "malformed release"
      expectChange True (unsubscribe session news)
      expectPress session (Just "https://example.invalid/release")
      putMVar aliasRead ()
      expectTrades session ["SYN"]
      expectPress session Nothing
      expectChange True (unsubscribe session press)
      readDelivery session >>= \value -> assert (value == Right (StreamData Heartbeat)) "press unsubscribe acknowledgement by local peer"
    takeMVar closed


localConfig :: Int -> SessionConfig
localConfig port = (defaultSessionConfig (LocalWebSocket port) "test+only")
  { reconnectDelayMicros = 20000 }

withPeer :: (Socket -> IO ()) -> (Int -> IO a) -> IO a
withPeer server use = bracket (socket AF_INET Stream defaultProtocol) close $ \listener -> do
  bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen listener 8
  port <- socketPort listener
  withAsync (server listener) $ \peer -> link peer >> use (fromIntegral port)

serve :: Socket -> (WS.Connection -> IO ()) -> IO ()
serve listener use = bracket (fst <$> accept listener) close $ \peer -> do
  pending <- WS.makePendingConnection peer WS.defaultConnectionOptions
  assert (WS.requestPath (WS.pendingRequest pending) == "/?token=test%2Bonly") "handshake path"
  WS.acceptRequest pending >>= use

expectCommand :: WS.Connection -> Command -> IO ()
expectCommand conn command = do
  bytes <- WS.receiveData conn
  let expected = eitherDecodeStrict' (encodeCommand command) :: Either String Value
  assert (eitherDecodeStrict' bytes == expected) "subscription command"

expectWire :: WS.Connection -> Text.Text -> Text.Text -> IO ()
expectWire conn ticker action = do
  bytes <- WS.receiveData conn
  let expected = object ["type" .= action, "symbol" .= ticker]
  assert (eitherDecodeStrict' bytes == Right expected) "documented subscription command"

expectClose :: WS.Connection -> IO ()
expectClose conn = do
  observed <- try (WS.receiveData conn :: IO ByteString)
  case observed of
    Left (WS.CloseRequest 1000 _) -> pure ()
    _ -> fail "expected a normal WebSocket close frame"

expectTrades :: Session -> [Text.Text] -> IO ()
expectTrades session symbols = do
  observed <- readDelivery session
  case observed of
    Right (StreamData (TradeBatch trades)) -> assert (map tradeSymbol trades == symbols) "received symbols"
    _ -> fail "expected trade batch"

expectChange :: Bool -> IO (Either SessionError Bool) -> IO ()
expectChange changed action = action >>= \result -> assert (result == Right changed) "subscription state"

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

checkedAction :: IO (Either SessionError ()) -> IO ()
checkedAction action = action >>= checked

assert :: Bool -> String -> IO ()
assert ok label = unless ok (fail label)
