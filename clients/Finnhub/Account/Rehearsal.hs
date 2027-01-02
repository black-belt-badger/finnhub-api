{-# LANGUAGE OverloadedStrings #-}

-- | A three-request rehearsal against a synthetic HTTP peer on loopback.
module Finnhub.Account.Rehearsal
  ( Command (..), parseCommand
  , RehearsalError (..), Outcome (..), Receipt (..), rehearse
  ) where

import Data.Aeson (ToJSON (toJSON), object, (.=))
import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, UTCTime, defaultTimeLocale, parseTimeM)
import qualified Finnhub as F
import qualified Finnhub.Client as HTTP
import qualified Finnhub.Events as Events
import Finnhub.Typed (typedValue)
import Text.Read (readMaybe)

data Command = ShowUsage | OnLoopback Int deriving (Eq, Show)

parseCommand :: [String] -> Maybe Command
parseCommand [] = Just ShowUsage
parseCommand ["--help"] = Just ShowUsage
parseCommand ["--loopback", raw]
  | length raw <= 5, all (\c -> c >= '0' && c <= '9') raw
  , Just port <- readMaybe raw, port > 0 && port <= 65535 = Just (OnLoopback port)
parseCommand _ = Nothing

data RehearsalError = InvalidFixturePort | InvalidRehearsalPlan deriving (Eq, Show)

data Outcome
  = InScope | Empty | Inconclusive | ScopeMismatch | AuthenticationFailed
  | AccountDenied | QuotaLimited | TimedOut | Rejected
  deriving (Eq, Show)

data Receipt = Receipt
  { receiptOperation :: Text
  , receiptRoute :: Text
  , receiptRequestedAt :: UTCTime
  , receiptMarket :: Text
  , receiptWindow :: Text
  , receiptOutcome :: Outcome
  } deriving (Eq, Show)

instance ToJSON Receipt where
  toJSON result = object
    [ "verification" .= ("loopback" :: Text)
    , "operation" .= receiptOperation result
    , "route" .= receiptRoute result
    , "requestedAt" .= receiptRequestedAt result
    , "market" .= receiptMarket result
    , "window" .= receiptWindow result
    , "outcome" .= label (receiptOutcome result)
    ]
    where
      label :: Outcome -> Text
      label InScope = "in-scope"
      label Empty = "empty"
      label Inconclusive = "inconclusive"
      label ScopeMismatch = "scope-mismatch"
      label AuthenticationFailed = "authentication-failed"
      label AccountDenied = "account-denied"
      label QuotaLimited = "quota-limited"
      label TimedOut = "timed-out"
      label Rejected = "rejected"

-- | Run each planned route at most once using a fixed dummy credential.
-- Receipts describe attempted routes only and retain no response values.
rehearse :: Int -> IO (Either RehearsalError [Receipt])
rehearse port
  | port < 1 || port > 65535 = pure (Left InvalidFixturePort)
  | otherwise = case rehearsalChecks of
      Left _ -> pure (Left InvalidRehearsalPlan)
      Right checks -> do
        result <- HTTP.withClientPolicy policy clock (HTTP.ClientConfig (HTTP.Loopback port) "rehearsal-only") $
          \client -> runChecks client checks
        pure (either (const (Left InvalidRehearsalPlan)) Right result)
  where
    policy = HTTP.defaultClientPolicy
      { HTTP.callsPerMinute = 3
      , HTTP.executionTimeoutMicros = 1000000
      , HTTP.responseTimeoutMicros = 1000000
      , HTTP.maxBodyBytes = 262144
      , HTTP.maxRetries = 0
      }
    clock = HTTP.systemClock
    runChecks _ [] = pure []
    runChecks client (runCheck : rest) = do
      receipt <- runCheck client
      if receiptOutcome receipt `elem` [InScope, Empty, Inconclusive]
        then (receipt :) <$> runChecks client rest
        else pure [receipt]

rehearsalChecks :: Either F.ValidationError [HTTP.Client -> IO Receipt]
rehearsalChecks = do
  ticker <- F.symbol fixtureSymbol
  earnings <- Events.companyEarnings fixtureSymbol (Just 4)
  recommendations <- Events.recommendationTrends fixtureSymbol
  pure
    [ check "profile snapshot" (F.companyProfile (F.BySymbol ticker)) profileOutcome
    , check "up to four recent quarters" earnings (rowsOutcome Events.surpriseSymbol hasEarnings . typedValue)
    , check "route default window" recommendations (rowsOutcome Events.recommendationSymbol hasRecommendations . typedValue)
    ]
  where
    hasEarnings row = validPeriod (Events.surprisePeriod row)
      && any isJust [Events.surpriseActual row, Events.surpriseEstimate row]
    hasRecommendations row = validPeriod (Events.recommendationPeriod row)
      && any isJust
        [ Events.recommendationStrongBuy row, Events.recommendationBuy row, Events.recommendationHold row
        , Events.recommendationSell row, Events.recommendationStrongSell row
        ]

check :: Text -> F.Operation a -> (a -> Outcome) -> HTTP.Client -> IO Receipt
check window operation inspect client = do
  requestedAt <- HTTP.wallTime HTTP.systemClock
  result <- HTTP.execute client operation
  pure (Receipt (F.operationId contract) route requestedAt "US" window (classify result))
  where
    contract = F.requestContract (F.describeRequest operation)
    route = "/" <> Text.intercalate "/" (F.restPrefix ++ F.pathSegments contract)
    classify (Right (F.Observed value)) = inspect value
    classify (Right (F.ExplicitNoData _)) = Empty
    classify (Right _) = Inconclusive
    classify (Left (HTTP.RejectedResponse F.AuthenticationFailed)) = AuthenticationFailed
    classify (Left (HTTP.RejectedResponse F.AccessDenied)) = AccountDenied
    classify (Left (HTTP.RejectedResponse F.RateLimited)) = QuotaLimited
    classify (Left HTTP.RequestTimedOut) = TimedOut
    classify (Left _) = Rejected

fixtureSymbol :: Text
fixtureSymbol = "SYNTH"

profileOutcome :: F.CompanyProfile -> Outcome
profileOutcome profile
  | conflicts fixtureSymbol (F.profileTicker profile) || conflicts "US" (F.profileCountry profile) = ScopeMismatch
  | F.profileTicker profile == Just fixtureSymbol
  , F.profileCountry profile == Just "US"
  , maybe False (not . Text.null . Text.strip) (F.profileName profile) = InScope
  | otherwise = Inconclusive

rowsOutcome :: (a -> Maybe Text) -> (a -> Bool) -> [a] -> Outcome
rowsOutcome rowSymbol substantial rows
  | any (conflicts fixtureSymbol . rowSymbol) rows = ScopeMismatch
  | any (\row -> rowSymbol row == Just fixtureSymbol && substantial row) rows = InScope
  | otherwise = Inconclusive

conflicts :: Text -> Maybe Text -> Bool
conflicts expected = maybe False (\actual -> not (Text.null actual) && actual /= expected)

validPeriod :: Maybe Text -> Bool
validPeriod period =
  case period >>= parseTimeM True defaultTimeLocale "%F" . Text.unpack :: Maybe Day of
    Just _ -> True
    Nothing -> False
