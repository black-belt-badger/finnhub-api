{-# LANGUAGE OverloadedStrings #-}

module StreamSpec (streamSpec) where

import Data.Aeson (Value (..), eitherDecodeStrict', object, (.=))
import Data.ByteString (ByteString)
import qualified Data.Aeson.KeyMap as Fields
import Finnhub.Stream
import Test.Hspec

streamSpec :: Spec
streamSpec = describe "stream frames" $ do
  it "encodes subscribe and unsubscribe with the raw venue symbol" $ do
    target <- either (fail . show) pure (tradeSubscription "SYNEX:COIN/USD")
    let command verb = Right $ object ["type" .= String verb, "symbol" .= String "SYNEX:COIN/USD"]
    shouldBe (eitherDecodeStrict' (encodeCommand (Subscribe target))) (command "subscribe")
    shouldBe (eitherDecodeStrict' (encodeCommand (Unsubscribe target))) (command "unsubscribe")
  it "keeps ordered trades, exact quantities, optional conditions and unknown fields" $ do
    let bytes = "{\"type\":\"trade\",\"future\":true,\"data\":[{\"s\":\"B\",\"p\":0.1234567890123456789,\"t\":1740000000001,\"v\":0,\"extra\":\"keep\"},{\"s\":\"A\",\"p\":12,\"t\":1740000000000,\"v\":1.5,\"c\":[\"B\",\"A\"]}]}"
    case decodeFrame bytes of
      Right (StreamFrame (TradeBatch [first, second]) fields) -> do
        shouldBe (map tradeSymbol [first, second]) ["B", "A"]
        shouldBe (tradeTimestampMillis first) 1740000000001
        shouldBe (tradePrice first) 0.1234567890123456789
        shouldBe (tradeVolume first) 0
        shouldBe (tradeConditions first) Nothing
        shouldBe (tradeConditions second) (Just ["B", "A"])
        shouldBe (Fields.lookup "extra" (tradeFields first)) (Just (String "keep"))
        shouldBe (Fields.lookup "future" fields) (Just (Bool True))
      other -> expectationFailure (show other)
  it "distinguishes no frame, an empty batch, a heartbeat and provider notices" $ do
    let quiet = Nothing :: Maybe ByteString
    shouldBe (traverse (fmap frameEvent . decodeFrame) quiet) (Right Nothing)
    shouldBe (fmap (Just . frameEvent) (decodeFrame "{\"type\":\"trade\",\"data\":[]}")) (Right (Just (TradeBatch [])))
    shouldBe (fmap frameEvent (decodeFrame "{\"type\":\"ping\"}")) (Right Heartbeat)
    shouldBe (fmap frameEvent (decodeFrame "{\"type\":\"error\",\"msg\":\"quota\"}")) (Right (ProviderStreamError (Just "quota")))
    shouldBe (fmap frameEvent (decodeFrame "{\"type\":\"extension\",\"data\":123}")) (Right (UnknownEvent "extension"))
  it "rejects malformed or incomplete trades without discarding a bad row" $ do
    shouldBe (decodeFrame "{") (Left InvalidFrameJSON)
    shouldBe (decodeFrame "{\"type\":\"trade\"}") (Left InvalidFrameShape)
    shouldBe (decodeFrame "{\"type\":\"trade\",\"data\":[{\"s\":\"A\",\"p\":1,\"t\":2,\"v\":0},{\"s\":\"B\"}]}") (Left InvalidFrameShape)
    shouldBe (decodeFrame "{\"type\":\"trade\",\"data\":[{\"s\":\"A\",\"p\":1,\"t\":2.5,\"v\":0}]}") (Left InvalidFrameShape)
