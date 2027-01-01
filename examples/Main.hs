{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import Data.Aeson (Value (String), object, (.=))
import Finnhub

main :: IO ()
main = do
  quoteExample
  companyIdentifierMigration
  providerFailureMigration

quoteExample :: IO ()
quoteExample = do
  ticker <- checked (symbol "SYN+TH&1")
  let operation = stockQuote ticker
      request = describeRequest operation
  print (method (requestContract request), restPrefix ++ pathSegments (requestContract request))
  print (requestQuery request)
  case ( interpretResponse operation 200 "{\"c\":0}"
       , interpretResponse operation 429 "{"
       ) of
    (Right (Observed quote), Left RateLimited) ->
      print (quoteCurrentPrice quote, quoteTimestampSeconds quote, RateLimited)
    other -> fail (show other)

companyIdentifierMigration :: IO ()
companyIdentifierMigration = do
  ticker <- checked (symbol "PAPER+ORCHARD")
  international <- checked (isin "XZORCHARD017")
  domestic <- checked (cusip "ORC123AB4")
  let query = requestQuery . describeRequest . companyProfile
  expect "symbol query" [("symbol", "PAPER+ORCHARD")] (query (BySymbol ticker))
  expect "ISIN query" [("isin", "XZORCHARD017")] (query (ByIsin international))
  expect "CUSIP query" [("cusip", "ORC123AB4")] (query (ByCusip domestic))
  expect "invalid ISIN" (Left (InvalidInput "isin")) (isin "ORCHARD")
  putStrLn "PASS CompanyIdentifier migration"

providerFailureMigration :: IO ()
providerFailureMigration = do
  ticker <- checked (symbol "PAPER+ORCHARD")
  let operation = stockQuote ticker
      bytes = "{\"error\":{\"code\":\"SYNTH_CLOSED\",\"message\":\"Synthetic feed closed\"},\"c\":\"withheld\"}"
      expected = object
        [ "error" .= object
            [ "code" .= String "SYNTH_CLOSED"
            , "message" .= String "Synthetic feed closed"
            ]
        , "c" .= String "withheld"
        ]
  case interpretResponse operation 200 bytes of
    Left (ProviderFailure payload) -> expect "provider payload" expected payload
    other -> fail ("expected a structured provider failure, got " ++ show other)
  expect "status takes precedence" (Left RateLimited) (interpretResponse operation 429 bytes)
  putStrLn "PASS ProviderFailure migration"

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label expected actual =
  unless (expected == actual) $
    fail (label ++ ": expected " ++ show expected ++ ", got " ++ show actual)
