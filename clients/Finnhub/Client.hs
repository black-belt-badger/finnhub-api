{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | HTTP transport for the pure Finnhub contracts.
module Finnhub.Client
  ( Client
  , Endpoint (..)
  , ClientConfig (..)
  , ClientError (..)
  , ClientPolicy (..)
  , defaultClientPolicy
  , Clock (..)
  , systemClock
  , withClient
  , withClientPolicy
  , ScopeError (..)
  , RequestGrant, grantRequest, grantInternationalFilings
  , AccountScope, newAccountScope, withAccountClient
  , withLocalClient
  , withApprovedInternationalFilingsClient
  , supportedLocalContracts
  , supportedHttpContracts
  , execute
  ) where

import Control.Exception (bracket, try)
import Data.Aeson (Value (..), encode)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as Fields
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Char8 as Char8
import qualified Data.ByteString.Lazy as Lazy
import Data.Char (isControl, isDigit)
import qualified Data.Text as Text
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, parseTimeM)
import qualified Finnhub as F
import Finnhub.Account.Budget
import Finnhub.AlternativeData (spendingArchiveContract)
import Finnhub.ReferenceLists (referenceContracts)
import Finnhub.Client.Pacing (Clock (..), Gate, acquire, newGate, systemClock)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (encodePathSegments, methodGet, methodPost, renderQuery, statusCode)
import System.Timeout (timeout)

-- | Production HTTPS or an HTTP peer on the local loopback interface.
data Endpoint = FinnhubHTTPS | Loopback Int
  deriving (Eq, Show)

-- | The token is sent in X-Finnhub-Token. Keep the configuration private.
data ClientConfig = ClientConfig
  { endpoint :: Endpoint
  , token :: Bytes.ByteString
  }

data Client = Client HTTP.Manager HTTP.Request ClientPolicy Clock Gate (F.Request -> Bool) (Maybe Budget)

-- | Exact method, path, query and JSON body approved for a named market.
-- The market label is supplied by the account owner. It is not inferred
-- from the spelling of an instrument identifier.
data RequestGrant = RequestGrant Text.Text F.Request

grantRequest :: Text.Text -> F.Operation a -> Either ScopeError RequestGrant
grantRequest = grantWith ordinary
  where
    ordinary contract = localEnabled contract && F.access contract /= F.ApprovalRequired

grantInternationalFilings :: Text.Text -> F.Operation a -> Either ScopeError RequestGrant
grantInternationalFilings = grantWith (\contract ->
  F.operationId contract == "international-filings" && F.access contract == F.ApprovalRequired)

grantWith :: (F.Contract -> Bool) -> Text.Text -> F.Operation a -> Either ScopeError RequestGrant
grantWith approved market operation
  | Text.null market || Text.strip market /= market || Text.any isControl market = Left InvalidScope
  | F.lifecycle contract /= F.Listed || not (approved contract) = Left InvalidScope
  | otherwise = Right (RequestGrant market request)
  where
    request = F.describeRequest operation
    contract = F.requestContract request

-- | Bind approval and the shared attempt counter to one destination and
-- credential. Reopening an HTTP manager does not reset the attempt cap.
data AccountScope = AccountScope Clock ClientConfig ClientPolicy Budget Gate [RequestGrant]

newAccountScope
  :: Clock -> ClientConfig -> ClientPolicy -> UTCTime -> Int -> [RequestGrant]
  -> IO (Either ScopeError AccountScope)
newAccountScope clock config policy expiry attempts grants
  | null grants || not (validPolicy policy) = pure (Left InvalidScope)
  | otherwise = do
      budget <- newBudget clock expiry attempts
      gate <- newGate (callsPerMinute policy)
      pure (fmap (\limit -> AccountScope clock config policy limit gate grants) budget)

withAccountClient
  :: AccountScope -> Text.Text -> (Client -> IO a) -> IO (Either ClientError a)
withAccountClient (AccountScope clock config policy budget gate grants) market use
  | null requests = pure (Left UnsupportedOperation)
  | otherwise = withScopedClient (`elem` requests) (Just (budget, gate)) policy clock config use
  where
    requests = [request | RequestGrant label request <- grants, label == market]

-- | Limits apply to one shared client. The execution deadline covers pacing,
-- retries and I/O. Time fields are in microseconds.
data ClientPolicy = ClientPolicy
  { callsPerMinute :: Int
  , executionTimeoutMicros :: Int
  , responseTimeoutMicros :: Int
  , maxBodyBytes :: Int
  , maxRetries :: Int
  , retryDelayMicros :: Int
  , maxRetryDelayMicros :: Int
  } deriving (Eq, Show)

-- | Free-plan pacing, 30 seconds overall, 10 seconds per HTTP response,
-- a 4 MiB body limit and retries disabled by default.
defaultClientPolicy :: ClientPolicy
defaultClientPolicy = ClientPolicy 60 30000000 10000000 (4 * 1024 * 1024) 0 250000 5000000

data ClientError
  = InvalidConfiguration
  | AccountScopeError ScopeError
  | ReservedTokenQuery
  | UnsupportedOperation
  | TransportFailure
  | RequestTimedOut
  | ResponseTooLarge
  | RejectedResponse F.ResponseError
  deriving (Eq, Show)

-- | Share one manager for the lifetime of the callback.
withClient :: ClientConfig -> (Client -> IO a) -> IO (Either ClientError a)
withClient = withClientPolicy defaultClientPolicy systemClock

-- | Share one manager and pacing state. Supply 'systemClock' in ordinary use.
withClientPolicy :: ClientPolicy -> Clock -> ClientConfig -> (Client -> IO a) -> IO (Either ClientError a)
withClientPolicy = withScopedClient (enabled . F.requestContract) Nothing

-- | Exercise additional listed operations through an explicitly loopback-only
-- connection. This client cannot use a production endpoint.
withLocalClient :: ClientPolicy -> Clock -> ClientConfig -> (Client -> IO a) -> IO (Either ClientError a)
withLocalClient = withLoopbackClient localEnabled

-- | Explicitly opt in to an international-filings fixture. This scope
-- remains loopback-only even when a production token is supplied.
withApprovedInternationalFilingsClient
  :: ClientPolicy -> Clock -> ClientConfig -> (Client -> IO a) -> IO (Either ClientError a)
withApprovedInternationalFilingsClient = withLoopbackClient scope
  where
    scope contract = localEnabled contract
      || F.operationId contract == "international-filings"
        && F.method contract == F.GET && F.lifecycle contract == F.Listed
        && F.access contract == F.ApprovalRequired

withLoopbackClient
  :: (F.Contract -> Bool) -> ClientPolicy -> Clock -> ClientConfig
  -> (Client -> IO a) -> IO (Either ClientError a)
withLoopbackClient scope policy clock config = case endpoint config of
  Loopback _ -> withScopedClient (scope . F.requestContract) Nothing policy clock config
  FinnhubHTTPS -> const (pure (Left InvalidConfiguration))

withScopedClient
  :: (F.Request -> Bool) -> Maybe (Budget, Gate) -> ClientPolicy -> Clock -> ClientConfig
  -> (Client -> IO a) -> IO (Either ClientError a)
withScopedClient scope account policy clock config use
  | not (validPolicy policy) = pure (Left InvalidConfiguration)
  | Bytes.null key || Bytes.any (\c -> c < 33 || c > 126) key = pure (Left InvalidConfiguration)
  | otherwise = case target of
      Nothing -> pure (Left InvalidConfiguration)
      Just (host, port, secure) -> do
        gate <- maybe (newGate (callsPerMinute policy)) (pure . snd) account
        bracket (HTTP.newManager settings) HTTP.closeManager $ \manager ->
          Right <$> use (Client manager HTTP.defaultRequest
            { HTTP.host = host, HTTP.port = port, HTTP.secure = secure
            , HTTP.requestHeaders = [("X-Finnhub-Token", key), ("Accept-Encoding", "identity")]
            , HTTP.decompress = const False
            , HTTP.responseTimeout = HTTP.responseTimeoutMicro (responseTimeoutMicros policy)
            , HTTP.redirectCount = 0
            , HTTP.checkResponse = \_ _ -> pure ()
            } policy clock gate scope (fst <$> account))
  where
    key = token config
    settings = HTTP.managerSetProxy HTTP.noProxy tlsManagerSettings
      { HTTP.managerRetryableException = const False }
    target = case endpoint config of
      FinnhubHTTPS -> Just ("finnhub.io", 443, True)
      Loopback port | port >= 1 && port <= 65535 -> Just ("127.0.0.1", port, False)
      Loopback _ -> Nothing

validPolicy :: ClientPolicy -> Bool
validPolicy policy = callsPerMinute policy > 0 && executionTimeoutMicros policy > 0
  && responseTimeoutMicros policy > 0 && maxBodyBytes policy > 0
  && maxRetries policy >= 0 && retryDelayMicros policy > 0
  && maxRetryDelayMicros policy >= retryDelayMicros policy

-- | The 28 listed GET operations in this client's initial scope.
supportedHttpContracts :: [F.Contract]
supportedHttpContracts = filter enabled F.supportedContracts

enabled :: F.Contract -> Bool
enabled contract =
  F.method contract == F.GET && F.lifecycle contract == F.Listed
    && F.access contract `elem` [F.FreeWithinLimits, F.AccessUnconfirmed]
    && F.operationId contract `elem`
      [ "company-profile2", "quote", "fda-committee-meeting-calendar"
      , "stock-lobbying", "stock-usa-spending", "stock-uspto-patent", "stock-visa-application"
      , "crypto-exchanges", "crypto-symbols", "country", "forex-exchanges", "forex-symbols"
      , "earnings-calendar", "company-earnings", "recommendation-trends", "ipo-calendar"
      , "company-news", "market-news", "symbol-search", "filings", "financials-reported"
      , "insider-sentiment", "insider-transactions", "market-holiday", "market-status"
      , "company-basic-financials", "company-peers", "stock-symbols"
      ]

-- | Supported by the loopback client. Listed here describes transport
-- coverage. Consult the catalog for account access and live evidence.
supportedLocalContracts :: [F.Contract]
supportedLocalContracts = filter localEnabled F.supportedContracts

localEnabled :: F.Contract -> Bool
localEnabled contract = enabled contract || contract `elem` referenceContracts || contract == spendingArchiveContract
  || F.lifecycle contract == F.Listed && case F.method contract of
    F.GET -> F.operationId contract `elem` (localPrices ++ localFinancials ++ localFunds ++ localAlternative ++ localFilingGets)
    F.POST -> F.operationId contract `elem` ["ai-chat", "global-filings-search", "search-in-filing"]

localPrices :: [Text.Text]
localPrices =
  [ "stock-nbbo", "stock-bidask", "stock-candles", "stock-basic-dividends", "stock-splits", "stock-tick"
  , "forex-candles", "forex-rates", "crypto-candles", "crypto-profile"
  , "technical-indicator", "pattern-recognition", "support-resistance", "aggregate-indicator"
  , "bond-price", "bond-profile", "bond-tick", "bond-yield-curve"
  ]

localFinancials :: [Text.Text]
localFinancials =
  [ "company-capex-estimates", "company-dps-estimates", "company-ebit-estimates"
  , "company-ebitda-estimates", "company-eps-estimates", "company-fcf-estimates"
  , "company-gross-income-estimates", "historical-price-target", "company-net-income-estimates"
  , "company-ocf-estimates", "company-pretax-income-estimates", "price-target"
  , "company-revenue-estimates", "upgrade-downgrade", "isin-change"
  , "symbol-change", "institutional-ownership", "institutional-portfolio"
  , "institutional-profile", "news-sentiment", "press-releases"
  , "sector-metric", "stock-dividends", "company-executive"
  , "filings-sentiment", "financials", "fund-ownership"
  , "historical-employee-count", "historical-market-cap", "ownership"
  , "price-metrics", "company-profile", "revenue-breakdown"
  , "similarity-index"
  ]

localFunds :: [Text.Text]
localFunds =
  [ "etfs-allocation", "etfs-country-exposure", "etfs-holdings"
  , "etfs-profile", "etfs-sector-exposure", "indices-constituents"
  , "economic-calendar", "economic-data", "economic-code"
  , "mutual-fund-country-exposure", "mutual-fund-eet", "mutual-fund-eet-pai"
  , "mutual-fund-holdings", "mutual-fund-profile", "mutual-fund-sector-exposure"
  ]

localAlternative :: [Text.Text]
localAlternative =
  [ "bank-branch", "congressional-trading", "earnings-call-live"
  , "company-earnings-quality-score", "company-esg-score", "company-historical-esg-score"
  , "investment-themes", "stock-presentation", "social-sentiment"
  , "supply-chain-relationships", "transcripts", "transcripts-list"
  , "newsroom", "revenue-breakdown2"
  ]

localFilingGets :: [Text.Text]
localFilingGets = ["global-filings-download", "global-filings-search-filter"]

-- | Execute an enabled operation and classify the response using its pure
-- interpreter. Transport errors omit exception details and request headers.
execute :: Client -> F.Operation a -> IO (Either ClientError (F.Response a))
execute (Client manager base policy clock gate scope budget) operation
  | any ((== "token") . Text.toCaseFold . fst) (F.requestQuery request) = pure (Left ReservedTokenQuery)
  | not (scope request) = pure (Left UnsupportedOperation)
  | otherwise = do
      lifetime <- maybe (pure maxBound) remainingMicros budget
      if lifetime == 0 then pure (Left (AccountScopeError ScopeExpired)) else do
        outcome <- timeout (min lifetime (executionTimeoutMicros policy)) (send retriesAllowed)
        pure (maybe (Left RequestTimedOut) id outcome)
  where
    request = F.describeRequest operation
    contract = F.requestContract request
    verb = case F.method contract of
      F.GET -> methodGet
      F.POST -> methodPost
    retriesAllowed = case F.method contract of
      F.GET -> maxRetries policy
      F.POST -> 0
    body = F.requestBody request
    outgoing = base
      { HTTP.method = verb
      , HTTP.requestBody = maybe (HTTP.RequestBodyBS Bytes.empty) (HTTP.RequestBodyLBS . encode) body
      , HTTP.requestHeaders = maybe id (const (("Content-Type", "application/json") :)) body (HTTP.requestHeaders base)
      , HTTP.path = Lazy.toStrict (toLazyByteString (encodePathSegments (F.restPrefix ++ F.pathSegments contract)))
      , HTTP.queryString = renderQuery True
          [(encodeUtf8 k, Just (encodeUtf8 v)) | (k, v) <- F.requestQuery request]
      }

    send retries = do
      acquire clock gate
      permit <- maybe (pure (Right ())) claimAttempt budget
      case permit of
        Left err -> pure (Left (AccountScopeError err))
        Right () -> sendAttempt retries

    sendAttempt retries = do
      result <- try (HTTP.withResponse outgoing manager readResponse)
      case result of
        Left (HTTP.HttpExceptionRequest _ detail) -> case detail of
          HTTP.ResponseTimeout -> retry TransportTimeout
          HTTP.ConnectionTimeout -> retry TransportTimeout
          HTTP.ConnectionFailure _ -> retry Transient
          HTTP.NoResponseDataReceived -> retry Transient
          _ -> pure (Left TransportFailure)
        Left (HTTP.InvalidUrlException _ _) -> pure (Left TransportFailure)
        Right (_, _, Nothing) -> pure (Left ResponseTooLarge)
        Right (status, retryAfter, Just body)
          | retries > 0 && status `elem` [429, 502, 503, 504] -> do
              delay <- retryDelay clock policy retryAfter
              case delay of
                Just wait -> sleepMicros clock wait >> send (retries - 1)
                Nothing -> pure (interpret status body)
          | otherwise -> pure (interpret status body)
      where
        retry kind
          | retries > 0 = sleepMicros clock (retryDelayMicros policy) >> send (retries - 1)
          | otherwise = pure (Left (case kind of
              TransportTimeout -> RequestTimedOut
              Transient -> TransportFailure))

    readResponse response = do
      let status = statusCode (HTTP.responseStatus response)
          retryAfter = lookup "Retry-After" (HTTP.responseHeaders response)
      bytes <- if status == 200
        then readBounded (maxBodyBytes policy) (HTTP.responseBody response)
        else pure (Just Bytes.empty)
      pure (status, retryAfter, bytes)

    interpret status bytes = either (Left . RejectedResponse . redact secret) Right $
      F.interpretResponse operation status bytes
    secret = decodeUtf8 (maybe Bytes.empty id (lookup "X-Finnhub-Token" (HTTP.requestHeaders base)))

data Retryable = TransportTimeout | Transient

readBounded :: Int -> HTTP.BodyReader -> IO (Maybe Bytes.ByteString)
readBounded limit body = loop limit []
  where
    loop remaining chunks = do
      chunk <- HTTP.brRead body
      if Bytes.null chunk
        then pure (Just (Bytes.concat (reverse chunks)))
        else if Bytes.length chunk > remaining
          then pure Nothing
          else loop (remaining - Bytes.length chunk) (chunk : chunks)

-- A delay beyond the configured cap leaves the original failure visible.
-- Cutting it short would send a request before the server allows it.
retryDelay :: Clock -> ClientPolicy -> Maybe Bytes.ByteString -> IO (Maybe Int)
retryDelay clock policy header = do
  declared <- case header of
    Just value | Char8.length value <= 128 -> parse (Char8.strip value)
    _ -> pure Nothing
  let delay = maybe (toInteger (retryDelayMicros policy)) id declared
  pure $ if delay > toInteger (maxRetryDelayMicros policy) then Nothing else Just (fromInteger delay)
  where
    parse value
      | not (Bytes.null value), Char8.all isDigit value
      , Just (seconds, rest) <- Char8.readInteger value, Bytes.null rest =
          pure (Just (seconds * 1000000))
      | Just instant <- parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" (Char8.unpack value) = do
          now <- wallTime clock
          pure (Just (max 0 (ceiling (diffUTCTime instant now * 1000000))))
      | otherwise = pure Nothing

redact :: Text.Text -> F.ResponseError -> F.ResponseError
redact tokenText err = case err of
  F.ProviderFailure payload | contains payload -> F.ProviderFailure Null
  F.MalformedJson detail -> F.MalformedJson (clean detail)
  F.ResponseShapeMismatch detail -> F.ResponseShapeMismatch (clean detail)
  _ -> err
  where
    clean = Text.unpack . Text.replace tokenText "[redacted]" . Text.pack
    secretIn = Text.isInfixOf tokenText
    contains (String value) = secretIn value
    contains (Object fields) = any (\(key, value) -> secretIn (Key.toText key) || contains value) (Fields.toList fields)
    contains (Array values) = any contains values
    contains _ = False
