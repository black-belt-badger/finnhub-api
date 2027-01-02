{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ExistentialQuantification #-}

module Finnhub.Account.Probe
  ( Probe (..), Outcome (..), outcomeLabel, continues
  , initialProbes, probeRequest, runProbe, identity, rowsOutcome, nonblank
  ) where

import Data.Maybe (isJust)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time (Day, defaultTimeLocale, parseTimeM)
import qualified Finnhub as F
import qualified Finnhub.Client as HTTP
import qualified Finnhub.Events as Events
import Finnhub.Typed (typedValue)

data Probe = forall a. Probe Text (F.Operation a) (a -> Outcome)

data Outcome
  = InScope | Empty | Inconclusive | Quiet | ScopeMismatch | AuthenticationFailed
  | AccountDenied | QuotaLimited | TimedOut | Malformed | Unsupported | Rejected
  deriving (Eq, Show)

outcomeLabel :: Outcome -> Text
outcomeLabel outcome = case outcome of
  InScope -> "in-scope"
  Empty -> "empty"
  Inconclusive -> "inconclusive"
  Quiet -> "quiet"
  ScopeMismatch -> "scope-mismatch"
  AuthenticationFailed -> "authentication-failed"
  AccountDenied -> "account-denied"
  QuotaLimited -> "quota-limited"
  TimedOut -> "timed-out"
  Malformed -> "malformed"
  Unsupported -> "unsupported"
  Rejected -> "rejected"

continues :: Outcome -> Bool
continues outcome = outcome `elem` [InScope, Empty, Inconclusive]

probeRequest :: Probe -> F.Request
probeRequest (Probe _ op _) = F.describeRequest op

runProbe :: HTTP.Client -> Probe -> IO Outcome
runProbe client (Probe _ op inspect) = classify <$> HTTP.execute client op
  where
    classify (Right (F.Observed value)) = inspect value
    classify (Right (F.ExplicitNoData _)) = Empty
    classify (Right _) = Inconclusive
    classify (Left (HTTP.RejectedResponse F.AuthenticationFailed)) = AuthenticationFailed
    classify (Left (HTTP.RejectedResponse F.AccessDenied)) = AccountDenied
    classify (Left (HTTP.RejectedResponse F.RateLimited)) = QuotaLimited
    classify (Left HTTP.RequestTimedOut) = TimedOut
    classify (Left (HTTP.RejectedResponse (F.MalformedJson _))) = Malformed
    classify (Left (HTTP.RejectedResponse (F.ResponseShapeMismatch _))) = Malformed
    classify (Left HTTP.UnsupportedOperation) = Unsupported
    classify (Left (HTTP.RejectedResponse (F.UnexpectedStatus status)))
      | status `elem` [404, 405, 410] = Unsupported
    classify (Left _) = Rejected

initialProbes :: Text -> Either F.ValidationError [Probe]
initialProbes symbol = do
  ticker <- F.symbol symbol
  earnings <- Events.companyEarnings symbol (Just 4)
  recommendations <- Events.recommendationTrends symbol
  pure
    [ Probe "profile snapshot" (F.companyProfile (F.BySymbol ticker)) profileOutcome
    , Probe "up to four recent quarters" earnings (rowsOutcome symbol Events.surpriseSymbol hasEarnings . typedValue)
    , Probe "route default window" recommendations (rowsOutcome symbol Events.recommendationSymbol hasRecommendations . typedValue)
    ]
  where
    profileOutcome profile
      | conflicts "US" (F.profileCountry profile) = ScopeMismatch
      | otherwise = identity symbol (F.profileTicker profile)
          (F.profileCountry profile == Just "US" && nonblank (F.profileName profile))
    hasEarnings row = validPeriod (Events.surprisePeriod row)
      && any isJust [Events.surpriseActual row, Events.surpriseEstimate row]
    hasRecommendations row = validPeriod (Events.recommendationPeriod row)
      && any isJust
        [ Events.recommendationStrongBuy row, Events.recommendationBuy row, Events.recommendationHold row
        , Events.recommendationSell row, Events.recommendationStrongSell row
        ]

nonblank :: Maybe Text -> Bool
nonblank = maybe False (not . Text.null . Text.strip)

conflicts :: Text -> Maybe Text -> Bool
conflicts expected = maybe False (\actual -> not (Text.null actual) && actual /= expected)

identity :: Text -> Maybe Text -> Bool -> Outcome
identity expected actual substantial
  | conflicts expected actual = ScopeMismatch
  | actual == Just expected && substantial = InScope
  | otherwise = Inconclusive

rowsOutcome :: Text -> (a -> Maybe Text) -> (a -> Bool) -> [a] -> Outcome
rowsOutcome expected rowSymbol substantial rows
  | ScopeMismatch `elem` verdicts = ScopeMismatch
  | InScope `elem` verdicts = InScope
  | otherwise = Inconclusive
  where
    verdicts = map (\row -> identity expected (rowSymbol row) (substantial row)) rows

validPeriod :: Maybe Text -> Bool
validPeriod period =
  case period >>= parseTimeM True defaultTimeLocale "%F" . Text.unpack :: Maybe Day of
    Just _ -> True
    Nothing -> False
