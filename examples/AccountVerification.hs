{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Aeson (encode, object, (.=))
import qualified Data.ByteString.Lazy.Char8 as JSON
import qualified Data.Text.IO as Text
import Data.Time (addUTCTime, getCurrentTime, utctDay)
import Finnhub (operationId)
import qualified Finnhub.Account.Verification as Check
import qualified Finnhub.Client as HTTP
import System.Environment (getArgs)
import Text.Read (readMaybe)

main :: IO ()
main = getArgs >>= run

run :: [String] -> IO ()
run [] = run ["--dry-run"]
run ["--dry-run"] = do
  today <- utctDay <$> getCurrentTime
  batches <- traverse (checked . Check.planFreeBatch today "SYNTH") [minBound .. maxBound]
  trades <- checked (Check.planTradeCheck "SYNTH")
  JSON.putStrLn (encode (object
    [ "plans" .= map (Check.describeBatch Check.Provider) (batches ++ [trades])
    , "unconfirmedCandidates" .= map operationId Check.candidateContracts
    ]))
run ["--loopback", raw]
  | Just port <- readMaybe raw = do
      now <- getCurrentTime
      batch <- checked (Check.planFreeBatch (utctDay now) "SYNTH" Check.FirstChecks)
      let destination = Check.Fixture port
      approval <- Check.approveBatch destination (addUTCTime 60 now) (Check.describeBatch destination batch) batch >>= checked
      receipts <- Check.runApprovedBatch HTTP.systemClock (fail "fixture must not load a credential") approval >>= checked
      JSON.putStrLn (encode receipts)
run ["--support"] = Text.putStr Check.supportMatrix
run ["--check-support", path] = do
  saved <- Text.readFile path
  if saved == Check.supportMatrix then pure () else fail "Support matrix is out of date"
run _ = fail "Usage: finnhub-account-verification [--dry-run | --loopback PORT | --support | --check-support FILE]"

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure
