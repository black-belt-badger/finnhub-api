{-# LANGUAGE OverloadedStrings #-}

-- | A three-request rehearsal against a synthetic HTTP peer on loopback.
module Finnhub.Account.Rehearsal
  ( Command (..), parseCommand
  , RehearsalError (..), Outcome (..), Receipt (..), rehearse
  ) where

import Data.Aeson (ToJSON (toJSON), object, (.=))
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (UTCTime)
import Finnhub.Account.Probe
import qualified Finnhub as F
import qualified Finnhub.Client as HTTP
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
    , "outcome" .= outcomeLabel (receiptOutcome result)
    ]

-- | Run each planned route at most once using a fixed dummy credential.
-- Receipts describe attempted routes only and retain no response values.
rehearse :: Int -> IO (Either RehearsalError [Receipt])
rehearse port
  | port < 1 || port > 65535 = pure (Left InvalidFixturePort)
  | otherwise = case initialProbes "SYNTH" of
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
    runChecks client (probe@(Probe window operation _) : rest) = do
      requestedAt <- HTTP.wallTime clock
      outcome <- runProbe client probe
      let contract = F.requestContract (F.describeRequest operation)
          route = "/" <> Text.intercalate "/" (F.restPrefix ++ F.pathSegments contract)
          receipt = Receipt (F.operationId contract) route requestedAt "US" window outcome
      if continues outcome then (receipt :) <$> runChecks client rest else pure [receipt]
