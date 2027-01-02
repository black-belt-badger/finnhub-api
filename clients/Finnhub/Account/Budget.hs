module Finnhub.Account.Budget
  ( ScopeError (..), Budget, newBudget, remainingMicros, claimAttempt
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar, newMVar)
import Data.Time (UTCTime, diffUTCTime)
import Finnhub.Client.Pacing (Clock (..))

data ScopeError = InvalidScope | ScopeExpired | AttemptLimitReached
  deriving (Eq, Show)

data Budget = Budget Clock UTCTime Integer (MVar Int)

newBudget :: Clock -> UTCTime -> Int -> IO (Either ScopeError Budget)
newBudget clock expiry attempts
  | attempts <= 0 = pure (Left InvalidScope)
  | otherwise = do
      start <- monotonicMicros clock
      now <- wallTime clock
      let spanMicros = microseconds expiry now
      if spanMicros <= 0
        then pure (Left ScopeExpired)
        else Right . Budget clock expiry (start + spanMicros) <$> newMVar attempts

-- | Clock corrections cannot extend the originally scheduled lifetime.
remainingMicros :: Budget -> IO Int
remainingMicros (Budget clock expiry deadline _) = do
  now <- wallTime clock
  ticks <- monotonicMicros clock
  pure (fromInteger (max 0 (minimum [microseconds expiry now, deadline - ticks, toInteger (maxBound :: Int)])))

-- | Charge immediately before initiating an attempt. A cancelled or failed
-- attempt is charged once because its remote outcome might be unknown.
claimAttempt :: Budget -> IO (Either ScopeError ())
claimAttempt budget@(Budget _ _ _ counter) = modifyMVar counter $ \remaining -> do
  time <- remainingMicros budget
  pure $ if time == 0 then (remaining, Left ScopeExpired)
    else if remaining == 0 then (remaining, Left AttemptLimitReached)
    else (remaining - 1, Right ())

microseconds :: UTCTime -> UTCTime -> Integer
microseconds later earlier = floor (diffUTCTime later earlier * 1000000)
