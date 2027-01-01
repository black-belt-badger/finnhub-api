module Finnhub.Client.Pacing
  ( Clock (..), systemClock, Gate, newGate, acquire
  ) where

import Control.Concurrent (MVar, modifyMVar, newMVar, threadDelay)
import Data.Sequence (Seq, ViewL (..), (|>))
import qualified Data.Sequence as Seq
import Data.Time.Clock (UTCTime, getCurrentTime)
import GHC.Clock (getMonotonicTimeNSec)

data Clock = Clock
  { monotonicMicros :: IO Integer
  , wallTime :: IO UTCTime
  , sleepMicros :: Int -> IO ()
  }

systemClock :: Clock
systemClock = Clock ((`div` 1000) . toInteger <$> getMonotonicTimeNSec) getCurrentTime threadDelay

-- The two queues are pruned on acquisition and bounded by their limits.
data Gate = Gate Int (MVar (Seq Integer, Seq Integer))

newGate :: Int -> IO Gate
newGate perMinute = Gate perMinute <$> newMVar (Seq.empty, Seq.empty)

acquire :: Clock -> Gate -> IO ()
acquire clock (Gate perMinute timestamps) = go
  where
    go = do
      delay <- modifyMVar timestamps $ \(pastSecond, pastMinute) -> do
        now <- monotonicMicros clock
        let liveSecond = Seq.dropWhileL (<= now - 1000000) pastSecond
            liveMinute = Seq.dropWhileL (<= now - 60000000) pastMinute
            wait = max (waitFor now 1000000 30 liveSecond)
                       (waitFor now 60000000 perMinute liveMinute)
        pure $ if wait == 0
          then ((liveSecond |> now, liveMinute |> now), 0)
          else ((liveSecond, liveMinute), wait)
      -- Waiting outside the lock makes a cancelled wait consume no permit.
      if delay == 0 then pure () else sleepMicros clock (fromInteger delay) >> go

waitFor :: Integer -> Integer -> Int -> Seq Integer -> Integer
waitFor now window limit times
  | Seq.length times < limit = 0
  | otherwise = case Seq.viewl times of
      earliest :< _ -> earliest + window - now
      EmptyL -> 0
