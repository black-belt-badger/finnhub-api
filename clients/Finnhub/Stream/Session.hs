{-# LANGUAGE OverloadedStrings #-}

-- | Multiplex Finnhub WebSocket subscriptions with bounded local resources.
module Finnhub.Stream.Session
  ( SessionManager, newSessionManager
  , Endpoint (..), SessionConfig (..), defaultSessionConfig
  , Session, SessionError (..), Delivery (..)
  , ScopeError (..), StreamGrant, grantSubscription, StreamScope, newStreamScope, withAccountSession
  , withSession, subscribe, unsubscribe, readDelivery, readDeliveryWithin, tryReadDelivery
  ) where

import Control.Concurrent (threadDelay)
import Control.Concurrent.Async (race_, withAsync)
import Control.Concurrent.STM
import Control.Exception (SomeAsyncException, SomeException, bracket, finally, fromException, tryJust)
import Control.Monad (unless, void, when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.IORef (atomicModifyIORef', newIORef, writeIORef)
import Data.Int (Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Char (isControl)
import Data.Time (UTCTime)
import Finnhub.Account.Budget
import Finnhub.Client.Pacing (Clock)
import Finnhub.Stream
import qualified Network.Connection as Connection
import Network.HTTP.Types.URI (urlEncode)
import qualified Network.TLS as TLS
import qualified Network.WebSockets as WS
import qualified Network.WebSockets.Stream as Wire
import System.Timeout (timeout)

newtype SessionManager = SessionManager (TVar (Set ByteString))

newSessionManager :: IO SessionManager
newSessionManager = SessionManager <$> newTVarIO Set.empty

-- | Production WSS with certificate verification, or a test peer on loopback.
data Endpoint = FinnhubWSS | LocalWebSocket Int
  deriving (Eq, Show)

-- | Time budgets are in microseconds. The token is sent in the WebSocket
-- handshake query, so the configuration deliberately has no Show instance.
data SessionConfig = SessionConfig
  { endpoint :: Endpoint
  , token :: ByteString
  , maxSubscriptions :: Int
  , queueCapacity :: Int
  , maxFrameBytes :: Int64
  , handshakeTimeoutMicros :: Int
  , reconnectAttempts :: Int
  , reconnectDelayMicros :: Int
  }

-- | Use the 50-symbol Free allowance as a local capacity policy. Account
-- eligibility and market subscriptions remain subject to provider access.
defaultSessionConfig :: Endpoint -> ByteString -> SessionConfig
defaultSessionConfig destination key =
  SessionConfig destination key 50 32 (1024 * 1024) 5000000 3 250000

-- | Approval binds a market label to an exact family and wire symbol.
data StreamGrant = StreamGrant Text Subscription

grantSubscription :: Text -> Subscription -> Either ScopeError StreamGrant
grantSubscription market target
  | Text.null market || Text.strip market /= market || Text.any isControl market = Left InvalidScope
  | otherwise = Right (StreamGrant market target)

-- | Dial attempts, including the first connection and every reconnect,
-- consume the same budget even when a session is reopened.
data StreamScope = StreamScope SessionConfig Budget [StreamGrant]

newStreamScope :: Clock -> SessionConfig -> UTCTime -> Int -> [StreamGrant] -> IO (Either ScopeError StreamScope)
newStreamScope _ _ _ _ [] = pure (Left InvalidScope)
newStreamScope clock config expiry attempts grants = do
  budget <- newBudget clock expiry attempts
  pure (fmap (\limit -> StreamScope config limit grants) budget)

withAccountSession
  :: SessionManager -> StreamScope -> Text -> (Session -> IO a) -> IO (Either SessionError a)
withAccountSession manager (StreamScope config budget grants) market use
  | Set.null allowed = pure (Left SubscriptionNotPermitted)
  | otherwise = do
      lifetime <- remainingMicros budget
      if lifetime == 0 then pure (Left (StreamScopeError ScopeExpired))
        else withSessionPolicy (Just budget) (`Set.member` allowed) manager config use
  where
    allowed = Set.fromList [target | StreamGrant label target <- grants, label == market]

type Subscriptions = Map Subscription Integer

data Session = Session
  { desired :: TVar Subscriptions
  , nextGeneration :: TVar Integer
  , pending :: TBQueue (Subscriptions, Delivery)
  , finished :: TMVar SessionError
  , capacity :: Int
  , allowedSubscription :: Subscription -> Bool
  , sessionBudget :: Maybe Budget
  }

data SessionError
  = InvalidSessionConfig
  | KeyAlreadyInUse
  | SubscriptionLimitReached
  | SubscriptionNotPermitted
  | StreamScopeError ScopeError
  | ReconnectLimitReached
  | SessionEnded
  deriving (Eq, Show)

data Delivery = StreamData StreamEvent | MalformedFrame FrameError
  deriving (Eq, Show)

-- | Reserve this key until the worker and socket have closed. The callback
-- can add subscriptions immediately. Writes complete locally before the
-- peer sees them, since the wire protocol has no subscription acknowledgement.
withSession
  :: SessionManager -> SessionConfig -> (Session -> IO a) -> IO (Either SessionError a)
withSession manager config = withSessionPolicy Nothing permits manager config
  where
    permits target = case endpoint config of
      FinnhubWSS -> subscriptionFamily target == Trades
      LocalWebSocket _ -> True

withSessionPolicy
  :: Maybe Budget -> (Subscription -> Bool)
  -> SessionManager -> SessionConfig -> (Session -> IO a) -> IO (Either SessionError a)
withSessionPolicy budget permits (SessionManager active) config use
  | not valid = pure (Left InvalidSessionConfig)
  | otherwise = bracket reserve release $ \reserved ->
      if not reserved then pure (Left KeyAlreadyInUse) else do
        session <- atomically $ Session <$> newTVar Map.empty <*> newTVar 0
          <*> newTBQueue (fromIntegral (queueCapacity config)) <*> newEmptyTMVar
          <*> pure (maxSubscriptions config) <*> pure permits <*> pure budget
        Right <$> withAsync (runSession budget config session `finally` finish session SessionEnded)
          (const (use session))
  where
    key = token config
    reserve = atomically $ do
      keys <- readTVar active
      if Set.member key keys then pure False else do
        writeTVar active (Set.insert key keys)
        pure True
    release reserved = if reserved then atomically (modifyTVar' active (Set.delete key)) else pure ()
    valid = not (Bytes.null key) && Bytes.length key <= 1024
      && not (Bytes.any (\c -> c < 33 || c > 126) key)
      && maxSubscriptions config > 0 && queueCapacity config > 0 && maxFrameBytes config > 0
      && handshakeTimeoutMicros config > 0 && reconnectAttempts config >= 0
      && reconnectDelayMicros config > 0
      && case endpoint config of
        FinnhubWSS -> True
        LocalWebSocket port -> port > 0 && port <= 65535

subscribe, unsubscribe :: Session -> Subscription -> IO (Either SessionError Bool)
subscribe session target
  | not (allowedSubscription session target) = pure (Left SubscriptionNotPermitted)
  | otherwise = changeSubscriptions session $ \current ->
      if Map.member target current then pure (Right False)
      else if Map.size current >= capacity session then pure (Left SubscriptionLimitReached)
      else do
        generation <- readTVar (nextGeneration session)
        writeTVar (nextGeneration session) (generation + 1)
        writeTVar (desired session) (Map.insert target generation current)
        pure (Right True)

unsubscribe session target = changeSubscriptions session $ \current -> do
  writeTVar (desired session) (Map.delete target current)
  pure (Right (Map.member target current))

changeSubscriptions
  :: Session -> (Subscriptions -> STM (Either SessionError Bool)) -> IO (Either SessionError Bool)
changeSubscriptions session change = do
  expired <- scopeExpired session
  if expired then do
    finishExpired session
    pure (Left (StreamScopeError ScopeExpired))
  else atomically $ do
    terminal <- tryReadTMVar (finished session)
    case terminal of
      Just reason -> pure (Left reason)
      Nothing -> readTVar (desired session) >>= change

scopeExpired :: Session -> IO Bool
scopeExpired session = maybe (pure False) (fmap (== 0) . remainingMicros) (sessionBudget session)

finishExpired :: Session -> IO ()
finishExpired session = atomically $ do
  void (flushTBQueue (pending session))
  void (tryPutTMVar (finished session) (StreamScopeError ScopeExpired))

-- | Wait for a frame or for the session to finish. Buffered rows for
-- subscriptions that have since been removed are discarded.
readDelivery :: Session -> IO (Either SessionError Delivery)
readDelivery session = do
  value <- receiveQueued session True
  case value of
    Nothing -> readDelivery session
    Just result -> pure result

-- | Wait for at most the specified number of microseconds. A quiet
-- interval has no implication about remote entitlement or market activity.
readDeliveryWithin :: Int -> Session -> IO (Maybe (Either SessionError Delivery))
readDeliveryWithin micros session = timeout micros (readDelivery session)

-- | Poll without waiting. Nothing represents a quiet stream.
tryReadDelivery :: Session -> IO (Maybe (Either SessionError Delivery))
tryReadDelivery session = receiveQueued session False

receiveQueued :: Session -> Bool -> IO (Maybe (Either SessionError Delivery))
receiveQueued session blocking = do
  expired <- scopeExpired session
  when expired (finishExpired session)
  result <- atomically $ do
    item <- (Just . Right <$> readTBQueue (pending session))
      `orElse` (Just . Left <$> readTMVar (finished session))
      `orElse` if blocking then retry else pure Nothing
    case item of
      Just (Right (snapshot, value)) -> do
        targets <- readTVar (desired session)
        let current = Map.keysSet (Map.filterWithKey (\target generation -> Map.lookup target targets == Just generation) snapshot)
        pure (Just (Right <$> eligible current value))
      Just (Left reason) -> pure (Just (Just (Left reason)))
      Nothing -> pure (Just Nothing)
  case result of
    Nothing -> receiveQueued session blocking
    Just item -> pure item

finish :: Session -> SessionError -> IO ()
finish session reason = atomically (void (tryPutTMVar (finished session) reason))

runSession :: Maybe Budget -> SessionConfig -> Session -> IO ()
runSession budget config session = case budget of
  Nothing -> connect (reconnectAttempts config)
  Just limit -> do
    lifetime <- remainingMicros limit
    if lifetime == 0 then expire
      else race_ (race_ (threadDelay lifetime >> expire) (atomically (void (readTMVar (finished session)))))
        (connect (reconnectAttempts config))
  where
    expire = finishExpired session
    connect retries = do
      permit <- maybe (pure (Right ())) claimAttempt budget
      case permit of
        Left err -> finish session (StreamScopeError err)
        Right () -> do
          _ <- tryNetwork (openConnection config (connected config session))
          ended <- atomically (not <$> isEmptyTMVar (finished session))
          unless ended $
            if retries == 0 then finish session ReconnectLimitReached
              else threadDelay (reconnectDelayMicros config) >> connect (retries - 1)

openConnection :: SessionConfig -> WS.ClientApp () -> IO ()
openConnection config use = do
  context <- Connection.initConnectionContext
  let (host, port, secure) = case endpoint config of
        FinnhubWSS -> ("ws.finnhub.io", 443, True)
        LocalWebSocket value -> ("127.0.0.1", value, False)
      tls = Connection.TLSSettingsSimple False False True
        (TLS.clientSupported (TLS.defaultParamsClient host ""))
      params = Connection.ConnectionParams host (fromIntegral port)
        (if secure then Just tls else Nothing) Nothing
      options = WS.defaultConnectionOptions
        { WS.connectionFramePayloadSizeLimit = WS.SizeLimit (maxFrameBytes config)
        , WS.connectionMessageDataSizeLimit = WS.SizeLimit (maxFrameBytes config)
        , WS.connectionStrictUnicode = True
        }
      authority = if secure then host else host ++ ":" ++ show port
      path = "/?token=" ++ Char8.unpack (urlEncode True (token config))
      budget = handshakeTimeoutMicros config
  bracket (timeout budget (Connection.connectTo context params))
    (mapM_ (void . timeout 250000 . Connection.connectionClose)) $ \connectedSocket -> flip mapM_ connectedSocket $ \socket -> do
      remaining <- newIORef (Just (65536 :: Int))
      bracket (Wire.makeStream (readChunk remaining socket) (writeChunk socket)) Wire.close $ \stream -> do
        connection <- timeout budget (WS.newClientConnection stream authority path options [])
        writeIORef remaining Nothing
        mapM_ use connection
  where
    readChunk remaining socket = do
      bytes <- Connection.connectionGetChunk socket
      overLimit <- atomicModifyIORef' remaining $ \allowance ->
        let left = subtract (Bytes.length bytes) <$> allowance
        in (left, maybe False (< 0) left)
      when overLimit (ioError (userError "WebSocket handshake too large"))
      pure (if Bytes.null bytes then Nothing else Just bytes)
    writeChunk socket = mapM_ (mapM_ (Connection.connectionPut socket) . Lazy.toChunks)

connected :: SessionConfig -> Session -> WS.Connection -> IO ()
connected config session ws = do
  atomically (void (flushTBQueue (pending session)))
  race_ (syncSubscriptions Map.empty) receive
    `finally` void (tryNetwork (timeout 250000 (WS.sendClose ws ("Session ended" :: ByteString))))
  where
    syncSubscriptions sent = do
      target <- atomically $ do
        current <- readTVar (desired session)
        if current == sent then retry else pure current
      sentAll <- timeout (handshakeTimeoutMicros config) $ do
        let changed from to = Map.keys (Map.filterWithKey (\key generation -> Map.lookup key to /= Just generation) from)
        mapM_ (sendCommand . Unsubscribe) (changed sent target)
        mapM_ (sendCommand . Subscribe) (changed target sent)
      expired <- scopeExpired session
      if expired then finishExpired session else mapM_ (const (syncSubscriptions target)) sentAll
    sendCommand command = do
      expired <- scopeExpired session
      unless expired (WS.sendTextData ws (encodeCommand command))
    receive = do
      bytes <- WS.receiveData ws
      let delivery = case decodeFrame bytes of
            Left err -> MalformedFrame err
            Right frame -> StreamData (case frameEvent frame of
              ProviderStreamError _ -> ProviderStreamError Nothing
              event -> event)
      expired <- scopeExpired session
      if expired then finishExpired session else do
        atomically $ do
          targets <- readTVar (desired session)
          mapM_ (writeTBQueue (pending session) . (,) targets) (eligible (Map.keysSet targets) delivery)
        receive

eligible :: Set Subscription -> Delivery -> Maybe Delivery
eligible targets (StreamData event) = case event of
  TradeBatch trades -> filterBatch Trades TradeBatch (matches tradeSubscription . tradeSymbol) trades
  NewsBatch news -> filterBatch News NewsBatch (matchesAny newsSubscription . newsRelated) news
  PressReleaseBatch releases ->
    filterBatch PressReleases PressReleaseBatch (matchesAny pressReleaseSubscription . pressSymbols) releases
  AmbiguousNews | not (hasFamily News || hasFamily PressReleases) -> Nothing
  _ -> Just (StreamData event)
  where
    hasFamily family = any ((== family) . subscriptionFamily) targets
    matches build symbol = either (const False) (`Set.member` targets) (build symbol)
    matchesAny build = maybe False (any (matches build . Text.strip) . Text.splitOn ",")
    filterBatch family batch keep items =
      let kept = filter keep items
      in if null kept && (not (null items) || not (hasFamily family)) then Nothing else Just (StreamData (batch kept))
eligible _ delivery = Just delivery

-- Synchronous failures may contain a request URL with the API token.
-- The session reports its retry outcome without exposing exception text.
tryNetwork :: IO a -> IO (Either SomeException a)
tryNetwork = tryJust $ \err -> case fromException err :: Maybe SomeAsyncException of
  Just _ -> Nothing
  Nothing -> Just err
