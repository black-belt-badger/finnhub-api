{-# LANGUAGE OverloadedStrings #-}

module AccountRehearsalSpec (accountRehearsalSpec) where

import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import Data.Aeson (Value (String), object, toJSON, (.=))
import qualified Data.ByteString as Bytes
import Data.Time.Clock (getCurrentTime)
import Finnhub.Account.Rehearsal
import qualified HttpFixture as Peer
import Network.Socket (Socket)
import Test.Hspec

accountRehearsalSpec :: Spec
accountRehearsalSpec = describe "Free account rehearsal" $ do
  it "requires explicit numeric loopback opt-in and defaults to usage" $ do
    parseCommand [] `shouldBe` Just ShowUsage
    parseCommand ["--help"] `shouldBe` Just ShowUsage
    parseCommand ["--loopback", "65535"] `shouldBe` Just (OnLoopback 65535)
    forM_ [["--live"], ["--loopback", "example.com"], ["--loopback", "0"],
           ["--loopback", "65536"], ["--loopback", "127.0.0.1:8080"],
           ["--loopback", "8080", "extra"]] $ \args ->
      parseCommand args `shouldBe` Nothing
    rehearse 0 >>= flip shouldBe (Left InvalidFixturePort)

  it "checks the three exact paths once and retains only sanitized receipt data" $ Peer.tested $ do
    let replies =
          [ respond "200 OK" [] "{\"ticker\":\"SYNTH\",\"country\":\"US\",\"name\":\"private synthetic company\"}"
          , respond "200 OK" [] "[]"
          , respond "200 OK" [] "[{\"symbol\":\"SYNTH\",\"period\":\"2024-02-29\",\"buy\":0}]"
          ]
    before <- getCurrentTime
    receipts <- runWith (zipWith (,) routes replies)
    after <- getCurrentTime
    map receiptOutcome receipts `shouldBe` [InScope, Empty, InScope]
    map receiptOperation receipts `shouldBe` ["company-profile2", "company-earnings", "recommendation-trends"]
    case receipts of
      receipt : _ -> do
        receiptRequestedAt receipt `shouldSatisfy` \time -> time >= before && time <= after
        toJSON receipt `shouldBe` object
          [ "verification" .= String "loopback"
          , "operation" .= String "company-profile2"
          , "route" .= String "/api/v1/stock/profile2"
          , "requestedAt" .= receiptRequestedAt receipt
          , "market" .= String "US"
          , "window" .= String "profile snapshot"
          , "outcome" .= String "in-scope"
          ]
      [] -> expectationFailure "expected a receipt for profile"

  it "keeps 200 responses with absent evidence inconclusive" $ Peer.tested $ do
    let replies =
          [ respond "200 OK" [] "{}"
          , respond "200 OK" [] "[{\"symbol\":\"SYNTH\",\"period\":\"2024-02-29\"}]"
          , respond "200 OK" [] "[{\"symbol\":\"SYNTH\",\"buy\":0,\"period\":\"2024-02-30\"}]"
          ]
    runWith (zip routes replies) >>= flip shouldBe [Inconclusive, Inconclusive, Inconclusive] . map receiptOutcome

  it "checks an observed earnings quarter with a zero EPS value" $ Peer.tested $ do
    let replies =
          [ respond "200 OK" [] "{\"ticker\":\"SYNTH\",\"country\":\"US\",\"name\":\"fixture\"}"
          , respond "200 OK" [] "[{\"symbol\":\"SYNTH\",\"period\":\"2024-02-29\",\"actual\":0}]"
          , respond "200 OK" [] "[]"
          ]
    runWith (zip routes replies) >>= flip shouldBe [InScope, InScope, Empty] . map receiptOutcome

  it "stops when a response discloses an out-of-scope market" $ Peer.tested $
    runWith [(profile, respond "200 OK" [] "{\"ticker\":\"SYNTH\",\"country\":\"CA\",\"name\":\"fixture\"}")]
      >>= flip shouldBe [ScopeMismatch] . map receiptOutcome

  it "stops when a returned row discloses an out-of-scope symbol" $ Peer.tested $ do
    let attempts =
          [ (profile, respond "200 OK" [] "{}")
          , (earnings, respond "200 OK" [] "[{\"symbol\":\"OTHER\",\"period\":\"2024-02-29\",\"actual\":0}]")
          ]
    runWith attempts >>= flip shouldBe [Inconclusive, ScopeMismatch] . map receiptOutcome

  it "stops on 401, 403, 429 and a stalled peer, with no automatic retry" $ Peer.tested $ do
    let failures =
          [ (respond "401 Unauthorized" [] "{}", AuthenticationFailed)
          , (respond "403 Forbidden" [] "{}", AccountDenied)
          , (respond "429 Too Many Requests" [("Retry-After", "0")] "{}", QuotaLimited)
          , (\_ -> threadDelay 2000000, TimedOut)
          ]
    forM_ failures $ \(reply, expected) ->
      runWith [(profile, reply)] >>= flip shouldBe [expected] . map receiptOutcome

type Route = (Bytes.ByteString, [(Bytes.ByteString, Maybe Bytes.ByteString)])

profile, earnings, recommendations :: Route
profile = ("/api/v1/stock/profile2", [("symbol", Just "SYNTH")])
earnings = ("/api/v1/stock/earnings", [("symbol", Just "SYNTH"), ("limit", Just "4")])
recommendations = ("/api/v1/stock/recommendation", [("symbol", Just "SYNTH")])

routes :: [Route]
routes = [profile, earnings, recommendations]

runWith :: [(Route, Socket -> IO ())] -> IO [Receipt]
runWith attempts = Peer.withPeer server $ \port -> rehearse port >>= either (fail . show) pure
  where
    server listener = do
      forM_ attempts $ \((path, query), reply) -> Peer.serve listener $ \connection request -> do
        Peer.requestVerb request `shouldBe` "GET"
        Peer.requestPath request `shouldBe` path
        Peer.requestParameters request `shouldBe` query
        lookup "x-finnhub-token" (Peer.requestHeaders request) `shouldBe` Just "rehearsal-only"
        Peer.capturedBody request `shouldBe` ""
        reply connection
      Peer.serve listener $ \_ request -> expectationFailure ("unexpected extra request to " ++ show (Peer.requestPath request))

respond :: Bytes.ByteString -> [(Bytes.ByteString, Bytes.ByteString)] -> Bytes.ByteString -> Socket -> IO ()
respond status headers bytes connection = Peer.reply connection status headers bytes
