{-# LANGUAGE OverloadedStrings #-}

module AccountScopeSpec (accountScopeSpec) where

import Control.Concurrent (newEmptyMVar, putMVar, takeMVar)
import Control.Concurrent.Async (race_)
import Control.Exception (bracket, try)
import Control.Monad (void)
import Data.Aeson (Value, eitherDecodeStrict')
import Data.ByteString (ByteString)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Time (addUTCTime, getCurrentTime)
import qualified Finnhub as F
import qualified Finnhub.Client as HTTP
import qualified Finnhub.Stream as Stream
import qualified Finnhub.Stream.Session as WS
import qualified HttpFixture as Peer
import qualified Network.Socket as Socket
import qualified Network.WebSockets as Wire
import Test.Hspec

accountScopeSpec :: Spec
accountScopeSpec = describe "account-scoped transport" $ do
  it "sends only the exact approved GET and POST, then enforces the shared attempt cap" $ Peer.tested $ do
    paid <- checked (F.restOperation F.BondProfile [("isin", F.QueryText "US0000000001")])
    adjacent <- checked (F.restOperation F.BondProfile [("isin", F.QueryText "US0000000002")])
    post <- checked (F.aiChat [F.ChatMessage "user" "Synthetic question"] (Just False))
    changed <- checked (F.aiChat [F.ChatMessage "user" "Different question"] (Just False))
    grants <- traverse checked [HTTP.grantRequest "US" paid, HTTP.grantRequest "US" post]
    let server listener = do
          Peer.serve listener $ \conn captured -> do
            Peer.requestVerb captured `shouldBe` "GET"
            Peer.requestPath captured `shouldBe` "/api/v1/bond/profile"
            Peer.requestParameters captured `shouldBe` [("isin", Just "US0000000001")]
            Peer.reply conn "200 OK" [] "{\"coupon\":0}"
          Peer.serve listener $ \conn captured -> do
            Peer.requestVerb captured `shouldBe` "POST"
            Peer.requestPath captured `shouldBe` "/api/v1/ai-chat"
            eitherDecodeStrict' (Peer.capturedBody captured) `shouldBe` Right (postBody post)
            Peer.reply conn "200 OK" [] "{\"content\":\"Synthetic\",\"sources\":[{\"url\":\"http://127.0.0.1:1/inert\"}]}"
    expiry <- addUTCTime 60 <$> getCurrentTime
    Peer.withPeer server $ \port -> do
      scope <- HTTP.newAccountScope HTTP.systemClock (httpConfig port) HTTP.defaultClientPolicy expiry 2 grants >>= checked
      denied <- HTTP.withAccountClient scope "EU" $ \client -> HTTP.execute client paid
      denied `shouldBe` Left HTTP.UnsupportedOperation
      result <- HTTP.withAccountClient scope "US" $ \client -> do
        HTTP.execute client adjacent >>= flip shouldBe (Left HTTP.UnsupportedOperation)
        HTTP.execute client changed >>= flip shouldBe (Left HTTP.UnsupportedOperation)
        HTTP.execute client paid >>= observed
        HTTP.execute client post >>= observed
      result `shouldBe` Right ()
      capped <- HTTP.withAccountClient scope "US" $ \client -> HTTP.execute client paid
      capped `shouldBe` Right (Left (HTTP.AccountScopeError HTTP.AttemptLimitReached))

  it "charges a retry and stops immediately when the attempt budget is exhausted" $ Peer.tested $ do
    op <- checked (F.restOperation F.BondProfile [("isin", F.QueryText "US0000000001")])
    grant <- checked (HTTP.grantRequest "US" op)
    expiry <- addUTCTime 60 <$> getCurrentTime
    Peer.withPeer (\listener -> Peer.serve listener $ \conn _ -> Peer.reply conn "503 Service Unavailable" [] "") $ \port -> do
      let policy = HTTP.defaultClientPolicy {HTTP.maxRetries = 1, HTTP.retryDelayMicros = 1}
      scope <- HTTP.newAccountScope HTTP.systemClock (httpConfig port) policy expiry 1 [grant] >>= checked
      result <- HTTP.withAccountClient scope "US" $ \client -> HTTP.execute client op
      result `shouldBe` Right (Left (HTTP.AccountScopeError HTTP.AttemptLimitReached))

  it "rejects expired grants and requires explicit international-filings approval" $ do
    filings <- checked (F.restOperation F.InternationalFilings [("country", F.QueryText "GB")])
    hidden <- checked (F.restOperation F.Covid19 [])
    failure (HTTP.grantRequest "GB" filings) `shouldBe` Just HTTP.InvalidScope
    failure (HTTP.grantRequest "US" hidden) `shouldBe` Just HTTP.InvalidScope
    grant <- checked (HTTP.grantInternationalFilings "GB" filings)
    now <- getCurrentTime
    expired <- HTTP.newAccountScope HTTP.systemClock (httpConfig 1) HTTP.defaultClientPolicy now 1 [grant]
    failure expired `shouldBe` Just HTTP.ScopeExpired

  it "permits one exact trade subscription, filters premium data and counts reconnects" $ Peer.tested $ do
    manager <- WS.newSessionManager
    trade <- checked (Stream.tradeSubscription "SYN")
    other <- checked (Stream.tradeSubscription "OTHER")
    premium <- checked (Stream.newsSubscription "SYN")
    grant <- checked (WS.grantSubscription "US" trade)
    expiry <- addUTCTime 60 <$> getCurrentTime
    closeFirst <- newEmptyMVar
    let server listener = wsPeer listener $ \conn -> do
          expectFrame conn "{\"type\":\"subscribe\",\"symbol\":\"SYN\"}"
          Wire.sendTextData conn ("{\"type\":\"news\",\"data\":[{\"id\":1,\"related\":\"SYN\"}]}" :: ByteString)
          Wire.sendTextData conn (tradeFrame 1)
          expectFrame conn "{\"type\":\"unsubscribe\",\"symbol\":\"SYN\"}"
          takeMVar closeFirst
    Peer.withPeer server $ \port -> do
      let config = (WS.defaultSessionConfig (WS.LocalWebSocket port) "sentinel") {WS.reconnectDelayMicros = 1000}
      scope <- WS.newStreamScope HTTP.systemClock config expiry 1 [grant] >>= checked
      wrongMarket <- WS.withAccountSession manager scope "EU" (const (pure ()))
      wrongMarket `shouldBe` Left WS.SubscriptionNotPermitted
      result <- WS.withAccountSession manager scope "US" $ \session -> do
        WS.subscribe session premium >>= flip shouldBe (Left WS.SubscriptionNotPermitted)
        WS.subscribe session other >>= flip shouldBe (Left WS.SubscriptionNotPermitted)
        WS.subscribe session trade >>= flip shouldBe (Right True)
        WS.subscribe session trade >>= flip shouldBe (Right False)
        WS.readDelivery session >>= tradeAt 1
        WS.readDeliveryWithin 20000 session >>= flip shouldBe Nothing
        WS.unsubscribe session trade >>= flip shouldBe (Right True)
        WS.unsubscribe session trade >>= flip shouldBe (Right False)
        putMVar closeFirst ()
        WS.readDelivery session >>= flip shouldBe (Left (WS.StreamScopeError HTTP.AttemptLimitReached))
      result `shouldBe` Right ()

  it "denies a command when the clock crosses expiry after opening the socket" $ Peer.tested $ do
    manager <- WS.newSessionManager
    trade <- checked (Stream.tradeSubscription "SYN")
    grant <- checked (WS.grantSubscription "US" trade)
    start <- getCurrentTime
    wall <- newIORef start
    closed <- newEmptyMVar
    let clock = HTTP.systemClock {HTTP.wallTime = readIORef wall}
    -- The peer accepts a handshake and stays available. A denied command
    -- must be rejected before it can enter the session's desired set.
    Peer.withPeer (\listener -> wsPeer listener $ \conn -> do
      Wire.sendTextData conn ("{\"type\":\"ping\"}" :: ByteString)
      observed <- try (Wire.receiveData conn :: IO ByteString)
      case observed of
        Left (Wire.CloseRequest _ _) -> putMVar closed ()
        other -> expectationFailure (show other)) $ \port -> do
      let config = WS.defaultSessionConfig (WS.LocalWebSocket port) "sentinel"
      scope <- WS.newStreamScope clock config (addUTCTime 60 start) 1 [grant] >>= checked
      result <- WS.withAccountSession manager scope "US" $ \session -> do
        WS.readDelivery session >>= flip shouldBe (Right (WS.StreamData Stream.Heartbeat))
        writeIORef wall (addUTCTime 61 start)
        WS.subscribe session trade >>= flip shouldBe (Left (WS.StreamScopeError HTTP.ScopeExpired))
        WS.readDelivery session >>= flip shouldBe (Left (WS.StreamScopeError HTTP.ScopeExpired))
        takeMVar closed
      result `shouldBe` Right ()

  it "discards old subscription generations and starts the next socket with a clean queue" $ Peer.tested $ do
    manager <- WS.newSessionManager
    trade <- checked (Stream.tradeSubscription "SYN")
    queued <- newEmptyMVar
    dropSocket <- newEmptyMVar
    endSocket <- newEmptyMVar
    nextSocket <- newEmptyMVar
    let sub = "{\"type\":\"subscribe\",\"symbol\":\"SYN\"}"
        unsub = "{\"type\":\"unsubscribe\",\"symbol\":\"SYN\"}"
        server listener = do
          wsPeerWith (Wire.defaultConnectionOptions {Wire.connectionOnPong = putMVar queued ()}) listener $ \conn -> do
            expectFrame conn sub
            Wire.sendTextData conn (tradeFrame 1)
            Wire.sendPing conn ("queued" :: ByteString)
            expectFrame conn unsub
            expectFrame conn sub
            Wire.sendTextData conn (tradeFrame 2)
            Wire.sendPing conn ("queued again" :: ByteString)
            Wire.sendTextData conn (tradeFrame 1)
            Wire.sendPing conn ("queued before reconnect" :: ByteString)
            -- Read control frames while waiting for permission to close.
            race_ (takeMVar dropSocket) $ do
              void (Wire.receiveDataMessage conn)

          wsPeer listener $ \conn -> do
            expectFrame conn sub
            putMVar nextSocket ()
            Wire.sendTextData conn (tradeFrame 3)
            takeMVar endSocket
    -- A server-side Pong confirms that the client has processed every
    -- earlier frame into its local queue before we mutate the subscription.
    Peer.withPeer server $ \port -> do
      let config = (WS.defaultSessionConfig (WS.LocalWebSocket port) "sentinel") {WS.reconnectDelayMicros = 1000}
      result <- WS.withSession manager config $ \session -> do
        WS.subscribe session trade >>= flip shouldBe (Right True)
        takeMVar queued
        WS.unsubscribe session trade >>= flip shouldBe (Right True)
        WS.subscribe session trade >>= flip shouldBe (Right True)
        takeMVar queued
        WS.readDelivery session >>= tradeAt 2
        takeMVar queued
        putMVar dropSocket ()
        takeMVar nextSocket
        WS.readDelivery session >>= tradeAt 3
        putMVar endSocket ()
      result `shouldBe` Right ()

failure :: Either e a -> Maybe e
failure = either Just (const Nothing)

postBody :: F.Operation a -> Value
postBody = maybe (error "expected POST body") id . F.requestBody . F.describeRequest

httpConfig :: Int -> HTTP.ClientConfig
httpConfig port = HTTP.ClientConfig (HTTP.Loopback port) "sentinel"

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

observed :: Show a => Either HTTP.ClientError (F.Response a) -> Expectation
observed (Right (F.Observed _)) = pure ()
observed other = expectationFailure (show other)

wsPeer :: Socket.Socket -> (Wire.Connection -> IO ()) -> IO ()
wsPeer = wsPeerWith Wire.defaultConnectionOptions

wsPeerWith :: Wire.ConnectionOptions -> Socket.Socket -> (Wire.Connection -> IO ()) -> IO ()
wsPeerWith options listener use = bracket (fst <$> Socket.accept listener) Socket.close $ \socket ->
  Wire.makePendingConnection socket options >>= Wire.acceptRequest >>= use

expectFrame :: Wire.Connection -> ByteString -> IO ()
expectFrame conn expected = do
  actual <- Wire.receiveData conn
  (eitherDecodeStrict' actual :: Either String Value) `shouldBe` eitherDecodeStrict' expected

tradeFrame :: Int -> ByteString
tradeFrame timestamp = if timestamp == 1
  then "{\"type\":\"trade\",\"data\":[{\"s\":\"SYN\",\"p\":0,\"v\":0,\"t\":1}]}"
  else if timestamp == 2
  then "{\"type\":\"trade\",\"data\":[{\"s\":\"SYN\",\"p\":0,\"v\":0,\"t\":2}]}"
  else "{\"type\":\"trade\",\"data\":[{\"s\":\"SYN\",\"p\":0,\"v\":0,\"t\":3}]}"

tradeAt :: Int -> Either WS.SessionError WS.Delivery -> Expectation
tradeAt stamp (Right (WS.StreamData (Stream.TradeBatch [row]))) =
  Stream.tradeTimestampMillis row `shouldBe` fromIntegral stamp
tradeAt _ other = expectationFailure (show other)
