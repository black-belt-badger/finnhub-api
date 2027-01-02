module Main (main) where

import Data.Aeson (encode)
import qualified Data.ByteString.Lazy.Char8 as Lazy
import Finnhub.Account.Rehearsal (Command (..), parseCommand, rehearse)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  command <- parseCommand <$> getArgs
  case command of
    Just ShowUsage -> putStrLn usage
    Just (OnLoopback port) -> rehearse port >>= either (die . show) (mapM_ (Lazy.putStrLn . encode))
    Nothing -> die usage

usage :: String
usage = "Usage: finnhub-account-rehearsal --loopback PORT (synthetic peer, no live mode)"
