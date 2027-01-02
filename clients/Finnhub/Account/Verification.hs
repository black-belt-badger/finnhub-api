{-# LANGUAGE OverloadedStrings #-}

-- | Plan local or individually authorized account verification. Describing
-- a plan is pure. Running it requires an explicitly approved destination,
-- exact plan and expiry.
module Finnhub.Account.Verification
  ( Batch, BatchName (..), planFreeBatch, planTradeCheck, planConfirmedCandidate
  , candidateContracts
  , Destination (..), describeBatch, ApprovedBatch, approveBatch
  , VerificationError (..), VerificationReceipt (..), Outcome (..)
  , runApprovedBatch, supportMatrix
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Data.Aeson (ToJSON (toJSON), Value, object, (.=))
import qualified Data.Aeson.KeyMap as Fields
import Data.ByteString (ByteString)
import Data.Char (isControl)
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime, addDays)
import qualified Finnhub as F
import qualified Finnhub.AlternativeData as Alt
import Finnhub.Account.Probe
import qualified Finnhub.Client as HTTP
import qualified Finnhub.Discovery as Discovery
import qualified Finnhub.Events as Events
import qualified Finnhub.Fundamentals as Fundamentals
import qualified Finnhub.Stream as Stream
import qualified Finnhub.Stream.Session as WS
import Finnhub.Typed (DateRange (..), rows, rowsSymbol, typedValue)
import System.Timeout (timeout)

data BatchName = FirstChecks | CompanyRecords | NewsAndCalendar | FederalDisclosures | PatentsAndVisas
  deriving (Bounded, Enum, Eq, Show)

data Batch
  = HttpBatch Text (Maybe Text) [Probe]
  | TradeCheck Stream.Subscription

planFreeBatch :: Day -> Text -> BatchName -> Either F.ValidationError Batch
planFreeBatch today symbol name = HttpBatch "US" Nothing <$> case name of
  FirstChecks -> initialProbes symbol
  CompanyRecords -> sequence
    [ make "recent SEC filing metadata"
        (Fundamentals.filings (Fundamentals.FilingFilter issuer Nothing (Just recentFilings) (Just today)))
        (rowsOutcome symbol Fundamentals.filingSymbol (nonblank . Fundamentals.filingAccession))
    , make "recent quarterly financials as reported"
        (Fundamentals.financialsReported (Fundamentals.ReportFilter issuer (Just Fundamentals.QuarterlyReports) (Just recentFilings) (Just today)))
        (\reports -> identity symbol (Fundamentals.reportedSymbol reports) (maybe False (any nonblankAccession) (Fundamentals.reportedRows reports)))
    , make "latest company metrics" (Fundamentals.companyBasicFinancials symbol)
        (\value -> identity symbol (Fundamentals.metricsSymbol value)
          (any (maybe False (not . Fields.null)) [Fundamentals.metrics value, Fundamentals.metricSeries value]))
    ]
  NewsAndCalendar -> sequence
    [ make "recent company news" (Events.companyNews symbol week)
        (rowsOutcome symbol Events.articleRelated (nonblank . Events.articleHeadline))
    , make "recent US earnings calendar" (Events.earningsCalendar calendar)
        (\value -> maybe Inconclusive (rowsOutcome symbol Events.eventSymbol (nonblank . Events.eventDate)) (Events.earningsEvents value))
    , make "country reference snapshot" Discovery.countries
        (\countries -> if any (\row -> Discovery.countryAlpha2 row == Just "US" && nonblank (Discovery.countryName row)) countries
          then InScope else Inconclusive)
    ]
  FederalDisclosures -> sequence
    [ make "recent lobbying disclosures" (Alt.stockLobbying symbol fortnight)
        (\value -> identity symbol (rowsSymbol value) (maybe False (any (nonblank . Alt.lobbyingDescription)) (rows value)))
    , make "recent federal awards" (Alt.stockUsaSpending symbol fortnight)
        (\value -> identity symbol (rowsSymbol value) (maybe False (any (isJust . Alt.awardTotalValue)) (rows value)))
    ]
  PatentsAndVisas -> sequence
    [ make "recent patent filings" (Alt.stockPatents symbol fortnight)
        (\value -> identity symbol (rowsSymbol value) (maybe False (any (nonblank . Alt.patentApplicationNumber)) (rows value)))
    , make "recent visa applications" (Alt.stockVisas symbol fortnight)
        (\value -> identity symbol (rowsSymbol value) (maybe False (any (nonblank . Alt.visaCaseNumber)) (rows value)))
    ]
  where
    make window built inspect = (\op -> Probe window op (inspect . typedValue)) <$> built
    issuer = Fundamentals.FilingSymbol symbol
    recentFilings = addDays (-90) today
    week = DateRange (addDays (-7) today) today
    fortnight = DateRange (addDays (-14) today) today
    calendar = Events.EarningsFilter (Just (addDays (-7) today)) (Just today) (Just symbol) (Just False)
    nonblankAccession = nonblank . Fundamentals.reportAccession

planTradeCheck :: Text -> Either F.ValidationError Batch
planTradeCheck symbol = TradeCheck <$> Stream.tradeSubscription symbol

candidateContracts :: [F.Contract]
candidateContracts = filter ((== F.AccessUnconfirmed) . F.access) HTTP.supportedHttpContracts

-- | Candidates require separate, recorded confirmation for this exact
-- request. Their useful payloads may lack response-side identity evidence,
-- so this generic candidate runner does not certify a matched observation.
planConfirmedCandidate :: Text -> Text -> Text -> F.Operation F.RestPayload -> Either VerificationError Batch
planConfirmedCandidate market evidence window operation
  | any invalidLabel [market, evidence, window] = Left InvalidApproval
  | contract `notElem` candidateContracts = Left UnsupportedPlan
  | otherwise = Right (HttpBatch market (Just evidence) [Probe window operation (const Inconclusive)])
  where
    invalidLabel value = Text.null (Text.strip value) || Text.any isControl value
    contract = F.requestContract (F.describeRequest operation)

data Destination = Fixture Int | Provider deriving (Eq, Show)

describeBatch :: Destination -> Batch -> Value
describeBatch destination batch = object
  [ "destination" .= case destination of
      Fixture port -> object ["mode" .= ("loopback" :: Text), "port" .= port]
      Provider -> object ["mode" .= ("production" :: Text)]
  , "market" .= batchMarket batch
  , "maximumCalls" .= length probes
  , "maximumConnections" .= (if null probes then 1 else 0 :: Int)
  , "maximumRetries" .= (0 :: Int)
  , "httpTimeoutMicros" .= HTTP.executionTimeoutMicros verificationPolicy
  , "maximumBodyBytes" .= HTTP.maxBodyBytes verificationPolicy
  , "quietIntervalMicros" .= quietInterval
  , "stopOn" .= (["scope mismatch", "authorization", "quota", "timeout", "malformed", "unsupported", "rejection"] :: [Text])
  , "checks" .= case batch of
      HttpBatch _ evidence _ -> map (httpDescription evidence) probes
      TradeCheck target ->
        [object ["operation" .= ("trade-stream" :: Text), "route" .= ("wss://ws.finnhub.io" :: Text),
                 "window" .= ("one bounded observation" :: Text), "symbol" .= Stream.subscriptionSymbol target]]
  ]
  where
    probes = case batch of HttpBatch _ _ entries -> entries; TradeCheck _ -> []

httpDescription :: Maybe Text -> Probe -> Value
httpDescription evidence probe@(Probe window _ _) = object
  [ "operation" .= F.operationId contract
  , "route" .= route contract
  , "query" .= F.requestQuery (probeRequest probe)
  , "window" .= window
  , "evidence" .= evidence
  ]
  where contract = F.requestContract (probeRequest probe)

route :: F.Contract -> Text
route contract = "/" <> Text.intercalate "/" (F.restPrefix ++ F.pathSegments contract)

batchMarket :: Batch -> Text
batchMarket (HttpBatch market _ _) = market
batchMarket (TradeCheck _) = "US"

data ApprovedBatch = ApprovedBatch Destination UTCTime Batch (MVar Bool)
data VerificationError = InvalidApproval | ExpiredApproval | ApprovalAlreadyUsed | MissingCredential | UnsupportedPlan | SetupRejected
  deriving (Eq, Show)

-- | Pin the exact displayed plan and destination before supplying credentials.
-- Callers own the permission decision and must obtain it separately.
approveBatch :: Destination -> UTCTime -> Value -> Batch -> IO (Either VerificationError ApprovedBatch)
approveBatch destination expiry reviewed batch
  | Fixture port <- destination, port < 1 || port > 65535 = pure (Left InvalidApproval)
  | reviewed /= describeBatch destination batch = pure (Left InvalidApproval)
  | otherwise = Right . ApprovedBatch destination expiry batch <$> newMVar False

data VerificationReceipt = VerificationReceipt
  { verificationMode :: Text
  , verificationOperation :: Text
  , verificationMarket :: Text
  , verificationWindow :: Text
  , verificationTime :: UTCTime
  , verificationOutcome :: Outcome
  } deriving (Eq, Show)

instance ToJSON VerificationReceipt where
  toJSON receipt = object
    [ "verification" .= verificationMode receipt, "operation" .= verificationOperation receipt
    , "market" .= verificationMarket receipt, "window" .= verificationWindow receipt
    , "requestedAt" .= verificationTime receipt, "outcome" .= outcomeLabel (verificationOutcome receipt)
    ]

-- | The token supplier is consulted only for a valid, unexpired Provider
-- approval. Receipts contain no arguments, URLs from replies, or raw
-- provider data and are returned to the caller for private handling.
runApprovedBatch
  :: HTTP.Clock -> IO (Maybe ByteString) -> ApprovedBatch
  -> IO (Either VerificationError [VerificationReceipt])
runApprovedBatch clock readCredential (ApprovedBatch destination expiry batch used) = do
  now <- HTTP.wallTime clock
  if now >= expiry then pure (Left ExpiredApproval) else do
    available <- modifyMVar used (\already -> pure (True, not already))
    if not available then pure (Left ApprovalAlreadyUsed) else do
      key <- case destination of Fixture _ -> pure (Just "verification-fixture"); Provider -> readCredential
      case key of
        Nothing -> pure (Left MissingCredential)
        Just credential -> case batch of
          HttpBatch market _ probes -> runHttp credential market probes
          TradeCheck target -> runTrade credential target
  where
    mode = case destination of Fixture _ -> "loopback"; Provider -> "production"
    receipt operation window started outcome =
      VerificationReceipt mode operation (batchMarket batch) window started outcome
    runHttp credential market probes = case traverse (grant market) probes of
      Left _ -> pure (Left UnsupportedPlan)
      Right grants -> do
        let endpoint = case destination of Fixture port -> HTTP.Loopback port; Provider -> HTTP.FinnhubHTTPS
        scope <- HTTP.newAccountScope clock (HTTP.ClientConfig endpoint credential)
          verificationPolicy expiry (length probes) grants
        case scope of
          Left HTTP.ScopeExpired -> pure (Left ExpiredApproval)
          Left _ -> pure (Left SetupRejected)
          Right approved -> do
            result <- HTTP.withAccountClient approved market (runChecks probes)
            pure (either (const (Left SetupRejected)) Right result)
    grant market (Probe _ op _) = HTTP.grantRequest market op
    runChecks [] _ = pure []
    runChecks (probe@(Probe window op _) : rest) client = do
      start <- HTTP.wallTime clock
      outcome <- runProbe client probe
      let record = receipt (F.operationId (F.requestContract (F.describeRequest op))) window start outcome
      if continues outcome then (record :) <$> runChecks rest client else pure [record]
    runTrade credential target = case WS.grantSubscription "US" target of
      Left _ -> pure (Left UnsupportedPlan)
      Right grant' -> do
        let endpoint = case destination of Fixture port -> WS.LocalWebSocket port; Provider -> WS.FinnhubWSS
            config = (WS.defaultSessionConfig endpoint credential) {WS.reconnectAttempts = 0, WS.handshakeTimeoutMicros = quietInterval}
        scope <- WS.newStreamScope clock config expiry 1 [grant']
        case scope of
          Left WS.ScopeExpired -> pure (Left ExpiredApproval)
          Left _ -> pure (Left SetupRejected)
          Right approved -> do
            manager <- WS.newSessionManager
            start <- HTTP.wallTime clock
            result <- WS.withAccountSession manager approved "US" $ \session -> do
              subscription <- WS.subscribe session target
              case subscription of
                Left _ -> pure Unsupported
                Right _ -> maybe Quiet id <$> timeout quietInterval (awaitTrade session)
            pure (either (const (Left SetupRejected)) (Right . (:[]) . receipt "trade-stream" "one bounded observation" start) result)
    awaitTrade session = do
      result <- WS.readDelivery session
      case result of
        Right (WS.StreamData (Stream.TradeBatch [])) -> pure Empty
        Right (WS.StreamData (Stream.TradeBatch _)) -> pure InScope
        Right (WS.MalformedFrame _) -> pure Malformed
        Right (WS.StreamData (Stream.ProviderStreamError _)) -> pure Rejected
        Right _ -> awaitTrade session
        Left (WS.StreamScopeError WS.ScopeExpired) -> pure TimedOut
        Left _ -> pure Rejected

quietInterval :: Int
quietInterval = 5000000

verificationPolicy :: HTTP.ClientPolicy
verificationPolicy = HTTP.defaultClientPolicy
  { HTTP.callsPerMinute = 30, HTTP.executionTimeoutMicros = 3000000
  , HTTP.responseTimeoutMicros = 2000000, HTTP.maxBodyBytes = 1048576, HTTP.maxRetries = 0
  }

supportMatrix :: Text
supportMatrix = Text.unlines $
  [ "# Finnhub release support matrix"
  , ""
  , "Generated from the public contract and transport lists. Account observations are unverified."
  , ""
  , "| Operation | Method and path | Published access | HTTP transport | Account evidence |"
  , "| --- | --- | --- | --- | --- |"
  ] ++ map row F.supportedContracts ++
  [ ""
  , "## Streams and additional modes"
  , ""
  , "- Trades use the default WebSocket session. News and press releases require explicit production scope."
  , "- Guide-only reference lists and the spending archive remain loopback-only."
  , "- International filings requires its own explicit approval."
  , "- [Free verification #22](https://github.com/black-belt-badger/finnhub-api/issues/22) and [restricted evaluation #23](https://github.com/black-belt-badger/finnhub-api/issues/23) own live account evidence."
  ]
  where
    row contract = "| " <> Text.intercalate " | "
      [ F.operationId contract, code (Text.pack (show (F.method contract)) <> " " <> route contract)
      , accessLabel (F.access contract), transport contract, F.liveEvidence contract
      ] <> " |"
    code value = "`" <> value <> "`"
    transport contract
      | contract `elem` HTTP.supportedHttpContracts = "Default and account-scoped"
      | F.lifecycle contract == F.OutsideMenu = "Pure only"
      | F.access contract == F.ApprovalRequired = "Explicit individual approval"
      | contract `elem` HTTP.supportedLocalContracts = "Account-scoped or loopback"
      | otherwise = "Pure only"
    accessLabel tier = case tier of
      F.FreeWithinLimits -> "Free within limits"
      F.AccessUnconfirmed -> "Unconfirmed"
      F.Paid -> "Paid"
      F.ApprovalRequired -> "Individual approval"
