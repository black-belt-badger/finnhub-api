{-# LANGUAGE OverloadedStrings #-}

-- | Multiplex Finnhub WebSocket subscriptions with bounded local resources.
module Finnhub.Stream.Session
  ( SessionManager, newSessionManager
  , Endpoint (..), SessionConfig (..), defaultSessionConfig
  , Session, SessionError (..), Delivery (..)
  , withSession, subscribe, unsubscribe, readDelivery, tryReadDelivery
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
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as Text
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

data Session = Session
  { desired :: TVar (Set Subscription)
  , pending :: TBQueue Delivery
  , finished :: TMVar SessionError
  , capacity :: Int
  }

data SessionError
  = InvalidSessionConfig
  | KeyAlreadyInUse
  | SubscriptionLimitReached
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
withSession (SessionManager active) config use
  | not valid = pure (Left InvalidSessionConfig)
  | otherwise = bracket reserve release $ \reserved ->
      if not reserved then pure (Left KeyAlreadyInUse) else do
        session <- atomically $ Session <$> newTVar Set.empty
          <*> newTBQueue (fromIntegral (queueCapacity config)) <*> newEmptyTMVar
          <*> pure (maxSubscriptions config)
        Right <$> withAsync (runSession config session `finally` finish session SessionEnded)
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
subscribe session target = changeSubscriptions session $ \current ->
  if Set.member target current then Right current
  else if Set.size current >= capacity session then Left SubscriptionLimitReached
  else Right (Set.insert target current)

unsubscribe session target = changeSubscriptions session (Right . Set.delete target)

changeSubscriptions
  :: Session -> (Set Subscription -> Either SessionError (Set Subscription)) -> IO (Either SessionError Bool)
changeSubscriptions session change = atomically $ do
  terminal <- tryReadTMVar (finished session)
  case terminal of
    Just reason -> pure (Left reason)
    Nothing -> do
      current <- readTVar (desired session)
      case change current of
        Left err -> pure (Left err)
        Right updated -> do
          unless (updated == current) (writeTVar (desired session) updated)
          pure (Right (updated /= current))

-- | Wait for a frame or for the session to finish. Buffered rows for
-- subscriptions that have since been removed are discarded.
readDelivery :: Session -> IO (Either SessionError Delivery)
readDelivery session = do
  value <- receiveQueued session True
  case value of
    Nothing -> readDelivery session
    Just result -> pure result

-- | Poll without waiting. Nothing represents a quiet stream.
tryReadDelivery :: Session -> IO (Maybe (Either SessionError Delivery))
tryReadDelivery session = receiveQueued session False

receiveQueued :: Session -> Bool -> IO (Maybe (Either SessionError Delivery))
receiveQueued session blocking = do
  result <- atomically $ do
    item <- (Just . Right <$> readTBQueue (pending session))
      `orElse` (Just . Left <$> readTMVar (finished session))
      `orElse` if blocking then retry else pure Nothing
    case item of
      Just (Right value) -> do
        targets <- readTVar (desired session)
        pure (Just (Right <$> eligible targets value))
      _ -> pure (Just item)
  case result of
    Nothing -> receiveQueued session blocking
    Just item -> pure item

finish :: Session -> SessionError -> IO ()
finish session reason = atomically (void (tryPutTMVar (finished session) reason))

runSession :: SessionConfig -> Session -> IO ()
runSession config session = connect (reconnectAttempts config)
  where
    connect retries = do
      _ <- tryNetwork (openConnection config (connected config session))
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
connected config session ws = race_ (syncSubscriptions Set.empty) receive
  `finally` void (tryNetwork (timeout 250000 (WS.sendClose ws ("Session ended" :: ByteString))))
  where
    syncSubscriptions sent = do
      target <- atomically $ do
        current <- readTVar (desired session)
        if current == sent then retry else pure current
      sentAll <- timeout (handshakeTimeoutMicros config) $ do
        mapM_ (WS.sendTextData ws . encodeCommand . Unsubscribe) (Set.difference sent target)
        mapM_ (WS.sendTextData ws . encodeCommand . Subscribe) (Set.difference target sent)
      mapM_ (const (syncSubscriptions target)) sentAll
    receive = do
      bytes <- WS.receiveData ws
      let delivery = case decodeFrame bytes of
            Left err -> MalformedFrame err
            Right frame -> StreamData (case frameEvent frame of
              ProviderStreamError _ -> ProviderStreamError Nothing
              event -> event)
      atomically $ do
        targets <- readTVar (desired session)
        mapM_ (writeTBQueue (pending session)) (eligible targets delivery)
      receive

eligible :: Set Subscription -> Delivery -> Maybe Delivery
eligible targets (StreamData event) = case event of
  TradeBatch trades -> filterBatch TradeBatch (matches tradeSubscription . tradeSymbol) trades
  NewsBatch news -> filterBatch NewsBatch (matchesAny newsSubscription . newsRelated) news
  PressReleaseBatch releases ->
    filterBatch PressReleaseBatch (matchesAny pressReleaseSubscription . pressSymbols) releases
  _ -> Just (StreamData event)
  where
    matches build symbol = either (const False) (`Set.member` targets) (build symbol)
    matchesAny build = maybe False (any (matches build . Text.strip) . Text.splitOn ",")
    filterBatch batch keep items =
      let kept = filter keep items
      in if null kept && not (null items) then Nothing else Just (StreamData (batch kept))
eligible _ delivery = Just delivery

-- Synchronous failures may contain a request URL with the API token.
-- The session reports its retry outcome without exposing exception text.
tryNetwork :: IO a -> IO (Either SomeException a)
tryNetwork = tryJust $ \err -> case fromException err :: Maybe SomeAsyncException of
  Just _ -> Nothing
  Nothing -> Just err
