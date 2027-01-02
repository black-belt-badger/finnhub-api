{-# LANGUAGE OverloadedStrings #-}

module VerificationSpec (verificationSpec) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Aeson (Value, object, (.:), (.=), withObject)
import Data.Aeson.Types (Parser, parseEither)
import qualified Data.ByteString as B
import Data.List (sort)
import Data.Text (Text)
import Data.Time (addUTCTime, fromGregorian, getCurrentTime)
import qualified Finnhub as F
import qualified Finnhub.Account.Verification as Check
import qualified Finnhub.Client as HTTP
import qualified HttpFixture as Peer
import qualified Network.Socket as Socket
import qualified Network.WebSockets as Wire
import Test.Hspec

verificationSpec :: Spec
verificationSpec = describe "authorized verification batches" $ do
  it "covers 13 published Free REST operations and holds 15 distinct candidates" $ do
    batches <- traverse (checked . Check.planFreeBatch today "SYNTH") [minBound .. maxBound]
    descriptions <- traverse (checked . parseEither readChecks . Check.describeBatch Check.Provider) batches
    sort (concat descriptions) `shouldBe` sort
      [ "company-profile2", "company-earnings", "recommendation-trends", "company-basic-financials"
      , "financials-reported", "filings", "company-news", "earnings-calendar", "country"
      , "stock-lobbying", "stock-usa-spending", "stock-uspto-patent", "stock-visa-application"
      ]
    length Check.candidateContracts `shouldBe` 15
    all ((== F.AccessUnconfirmed) . F.access) Check.candidateContracts `shouldBe` True
    all ((<= 3) . length) descriptions `shouldBe` True
  it "pins the destination and request, and fails before reading a token for expired approval" $ do
    batch <- checked (Check.planFreeBatch today "SYNTH" Check.FirstChecks)
    now <- getCurrentTime
    incorrect <- Check.approveBatch Check.Provider now (object ["destination" .= ("unexpected" :: Text)]) batch
    either Just (const Nothing) incorrect `shouldBe` Just Check.InvalidApproval
    approved <- Check.approveBatch Check.Provider now (Check.describeBatch Check.Provider batch) batch >>= checked
    Check.runApprovedBatch HTTP.systemClock (fail "expired approval read a credential") approved
      >>= flip shouldBe (Left Check.ExpiredApproval)
  it "requires confirmation evidence before a candidate enters a plan" $ do
    candidate <- checked (F.restOperation F.SymbolSearch [("q", F.QueryText "SYNTH")])
    paid <- checked (F.restOperation F.BondProfile [("isin", F.QueryText "US0000000001")])
    either Just (const Nothing) (Check.planConfirmedCandidate "US" "" "lookup" candidate)
      `shouldBe` Just Check.InvalidApproval
    either Just (const Nothing) (Check.planConfirmedCandidate "US" "fixture approval" "snapshot" paid)
      `shouldBe` Just Check.UnsupportedPlan
    batch <- checked (Check.planConfirmedCandidate "US" "fixture approval" "lookup" candidate)
    checked (parseEither readChecks (Check.describeBatch Check.Provider batch)) >>= flip shouldBe ["symbol-search"]
  it "runs the approved first three checks with only a fixture key and sanitized outcomes" $ Peer.tested $ do
    batch <- checked (Check.planFreeBatch today "SYNTH" Check.FirstChecks)
    let server listener = do
          respond listener "/api/v1/stock/profile2" [("symbol", Just "SYNTH")]
            "{\"ticker\":\"SYNTH\",\"name\":\"Synthetic secret\",\"country\":\"US\"}"
          respond listener "/api/v1/stock/earnings" [("symbol", Just "SYNTH"),("limit", Just "4")] "[]"
          respond listener "/api/v1/stock/recommendation" [("symbol", Just "SYNTH")]
            "[{\"symbol\":\"SYNTH\",\"period\":\"2026-12-01\",\"hold\":0}]"
    Peer.withPeer server $ \port -> do
      approved <- approveFixture port batch
      result <- Check.runApprovedBatch HTTP.systemClock (fail "fixture called credential supplier") approved >>= checked
      map Check.verificationOutcome result `shouldBe` [Check.InScope, Check.Empty, Check.InScope]
      show result `shouldNotContain` "Synthetic secret"
      show result `shouldNotContain` "SYNTH"
      Check.runApprovedBatch HTTP.systemClock (fail "approval reuse called credential supplier") approved
        >>= flip shouldBe (Left Check.ApprovalAlreadyUsed)
  forM_ rejectionCases $ \(label, status, body, expected) ->
    it ("stops on " ++ label) $ Peer.tested $ do
      batch <- checked (Check.planFreeBatch today "SYNTH" Check.FirstChecks)
      let server listener = Peer.serve listener $ \conn request -> do
            Peer.requestPath request `shouldBe` "/api/v1/stock/profile2"
            Peer.reply conn status [] body
      Peer.withPeer server $ \port -> do
        approval <- approveFixture port batch
        result <- Check.runApprovedBatch HTTP.systemClock (fail "fixture called credential supplier") approval >>= checked
        map Check.verificationOutcome result `shouldBe` [expected]
  it "stops when the approved HTTP check times out" $ Peer.tested $ do
    batch <- checked (Check.planFreeBatch today "SYNTH" Check.FirstChecks)
    let server listener = Peer.serve listener $ \_ _ -> threadDelay 5000000
    Peer.withPeer server $ \port -> do
      approval <- approveFixture port batch
      result <- Check.runApprovedBatch HTTP.systemClock (fail "fixture called credential supplier") approval >>= checked
      map Check.verificationOutcome result `shouldBe` [Check.TimedOut]
  it "reports a quiet socket as inconclusive after one connection" $ Peer.tested $ do
    batch <- checked (Check.planTradeCheck "SYNTH")
    let server listener = bracket (fst <$> Socket.accept listener) Socket.close $ \socket -> do
          peer <- Wire.makePendingConnection socket Wire.defaultConnectionOptions
          Wire.requestPath (Wire.pendingRequest peer) `shouldBe` "/?token=verification-fixture"
          conn <- Wire.acceptRequest peer
          incoming <- Wire.receiveData conn :: IO B.ByteString
          incoming `shouldSatisfy` B.isInfixOf "SYNTH"
          Wire.sendTextData conn ("{\"type\":\"ping\"}" :: B.ByteString)
          -- The fixture stays quiet through the observation window.
          threadDelay 7000000
    Peer.withPeer server $ \port -> do
      approval <- approveFixture port batch
      result <- Check.runApprovedBatch HTTP.systemClock (fail "fixture called credential supplier") approval >>= checked
      map Check.verificationOutcome result `shouldBe` [Check.Quiet]
  where
    today = fromGregorian 2027 1 2
    readChecks :: Value -> Parser [Text]
    readChecks = withObject "plan" $ \plan -> do
      calls <- plan .: "maximumCalls"
      checks <- plan .: "checks"
      ids <- traverse (withObject "check" (.: "operation")) checks
      if length ids == calls then pure ids else fail "unexpected planned call count"

approveFixture :: Int -> Check.Batch -> IO Check.ApprovedBatch
approveFixture port batch = do
  expiry <- addUTCTime 60 <$> getCurrentTime
  let destination = Check.Fixture port
  Check.approveBatch destination expiry (Check.describeBatch destination batch) batch >>= checked

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

respond :: Socket.Socket -> B.ByteString -> [(B.ByteString, Maybe B.ByteString)] -> B.ByteString -> IO ()
respond listener path query body = Peer.serve listener $ \conn captured -> do
  Peer.requestPath captured `shouldBe` path
  Peer.requestParameters captured `shouldBe` query
  lookup "x-finnhub-token" (Peer.requestHeaders captured) `shouldBe` Just "verification-fixture"
  Peer.reply conn "200 OK" [] body

rejectionCases :: [(String, B.ByteString, B.ByteString, Check.Outcome)]
rejectionCases =
  [ ("authentication", "401 Unauthorized", "", Check.AuthenticationFailed)
  , ("account denial", "403 Forbidden", "", Check.AccountDenied)
  , ("throttling", "429 Too Many Requests", "", Check.QuotaLimited)
  , ("an unsupported route", "404 Not Found", "", Check.Unsupported)
  , ("malformed JSON", "200 OK", "{", Check.Malformed)
  , ("a different market", "200 OK", "{\"ticker\":\"SYNTH\",\"country\":\"GB\"}", Check.ScopeMismatch)
  ]
