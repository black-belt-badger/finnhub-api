{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | HTTP transport for the pure Finnhub contracts.
module Finnhub.Client
  ( Client
  , Endpoint (..)
  , ClientConfig (..)
  , ClientError (..)
  , withClient
  , supportedHttpContracts
  , execute
  ) where

import Control.Exception (bracket, try)
import qualified Data.ByteString as Bytes
import qualified Data.Text as Text
import Data.Text.Encoding (encodeUtf8)
import qualified Finnhub as F
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Client.TLS (tlsManagerSettings)
import Network.HTTP.Types (encodePathSegments, methodGet, renderQuery, statusCode)
import Data.ByteString.Builder (toLazyByteString)
import qualified Data.ByteString.Lazy as Lazy

-- | Production HTTPS or an HTTP peer on the local loopback interface.
data Endpoint = FinnhubHTTPS | Loopback Int
  deriving (Eq, Show)

-- | The token is sent in X-Finnhub-Token. Keep the configuration private.
data ClientConfig = ClientConfig
  { endpoint :: Endpoint
  , token :: Bytes.ByteString
  }

data Client = Client HTTP.Manager HTTP.Request

data ClientError
  = InvalidConfiguration
  | ReservedTokenQuery
  | UnsupportedOperation
  | TransportFailure
  | RejectedResponse F.ResponseError
  deriving (Eq, Show)

-- | Share one manager for the lifetime of the callback.
withClient :: ClientConfig -> (Client -> IO a) -> IO (Either ClientError a)
withClient config use
  | Bytes.null key || Bytes.any (\c -> c < 33 || c > 126) key = pure (Left InvalidConfiguration)
  | otherwise = case target of
      Nothing -> pure (Left InvalidConfiguration)
      Just (host, port, secure) ->
        bracket (HTTP.newManager settings) HTTP.closeManager $ \manager ->
          Right <$> use (Client manager HTTP.defaultRequest
            { HTTP.host = host, HTTP.port = port, HTTP.secure = secure
            , HTTP.requestHeaders = [("X-Finnhub-Token", key)]
            , HTTP.redirectCount = 0
            , HTTP.checkResponse = \_ _ -> pure ()
            })
  where
    key = token config
    settings = HTTP.managerSetProxy HTTP.noProxy tlsManagerSettings
      { HTTP.managerRetryableException = const False }
    target = case endpoint config of
      FinnhubHTTPS -> Just ("finnhub.io", 443, True)
      Loopback port | port >= 1 && port <= 65535 -> Just ("127.0.0.1", port, False)
      Loopback _ -> Nothing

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

-- | Execute an enabled operation and classify the response using its pure
-- interpreter. Transport errors omit exception details and request headers.
execute :: Client -> F.Operation a -> IO (Either ClientError (F.Response a))
execute (Client manager base) operation
  | any ((== "token") . Text.toCaseFold . fst) (F.requestQuery request) = pure (Left ReservedTokenQuery)
  | not (enabled contract) = pure (Left UnsupportedOperation)
  | otherwise = do
      result <- try (HTTP.httpLbs outgoing manager)
      pure $ case result of
        Left (_ :: HTTP.HttpException) -> Left TransportFailure
        Right response -> either (Left . RejectedResponse) Right $
          F.interpretResponse operation (statusCode (HTTP.responseStatus response))
            (Lazy.toStrict (HTTP.responseBody response))
  where
    request = F.describeRequest operation
    contract = F.requestContract request
    outgoing = base
      { HTTP.method = methodGet
      , HTTP.path = Lazy.toStrict (toLazyByteString (encodePathSegments (F.restPrefix ++ F.pathSegments contract)))
      , HTTP.queryString = renderQuery True
          [(encodeUtf8 k, Just (encodeUtf8 v)) | (k, v) <- F.requestQuery request]
      }
