{-# LANGUAGE OverloadedStrings #-}

module EnterpriseSpec (enterpriseSpec) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), encode, object, (.=))
import qualified Data.ByteString.Lazy as Lazy
import Data.Time.Calendar (fromGregorian)
import Finnhub
import qualified Finnhub.Client as HTTP
import qualified HttpFixture as Peer
import Test.Hspec

enterpriseSpec :: Spec
enterpriseSpec = describe "alternative data and enterprise dispatch" $ do
  it "sends ordered AI Chat messages and keeps both JSON metadata variants in order" $ Peer.tested $ do
    let turns = [ChatMessage "system" "brief", ChatMessage "user" "SYN & CO"]
        expected = object
          [ "messages" .= [message "system" "brief", message "user" "SYN & CO"]
          , "stream" .= False
          ]
        label = String "synthetic"
        metadata = object ["label" .= label]
        response = object
          [ "content" .= label, "relatedQueries" .= [label, metadata], "widgets" .= [metadata, label] ]
        runPeer listener = Peer.serve listener $ \connection request -> do
          Peer.assertJsonPost "/api/v1/ai-chat" expected request
          Peer.reply connection "200 OK" [("Content-Type", "application/json")] (Lazy.toStrict (encode response))
    operation <- either (fail . show) pure (aiChat turns (Just False))
    (() <$ aiChat turns (Just True)) `shouldBe` Left (InvalidInput "stream")
    Peer.withPeer runPeer $ \port -> do
      result <- HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock
        (HTTP.ClientConfig (HTTP.Loopback port) "test-only") $ \client -> HTTP.execute client operation
      case result of
        Right (Right (Observed payload)) -> restPayloadJSON payload `shouldBe` response
        other -> expectationFailure (show other)

  it "contracts for the two outside-menu operations remain pure and dispatch is refused" $ do
    let day = QueryDate (fromGregorian 2024 2 29)
        held =
          [ (AirlinePriceIndex, [("airline", QueryText "SYN"), ("from", day), ("to", day)])
          , (Covid19, [])
          ]
        config = HTTP.ClientConfig (HTTP.Loopback 1) "test-only"
    forM_ held $ \(route, args) -> do
      let contract = restContract route
      lifecycle contract `shouldBe` OutsideMenu
      access contract `shouldBe` AccessUnconfirmed
      operation <- either (fail . show) pure (restOperation route args)
      HTTP.withClient config (\client -> HTTP.execute client operation)
        >>= flip shouldBe (Right (Left HTTP.UnsupportedOperation))
      HTTP.withLocalClient HTTP.defaultClientPolicy HTTP.systemClock config (\client -> HTTP.execute client operation)
        >>= flip shouldBe (Right (Left HTTP.UnsupportedOperation))
  where
    message role content = object ["role" .= String role, "content" .= String content]
