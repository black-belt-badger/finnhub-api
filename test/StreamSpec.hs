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
  it "keeps a legitimate symbol suffix intact" $ do
    target <- either (fail . show) pure (newsSubscription "SYN-news")
    eitherDecodeStrict' (encodeCommand (Subscribe target)) `shouldBe`
      Right (object ["type" .= String "subscribe-news", "symbol" .= String "SYN-news"])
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
  it "encodes premium and Enterprise suffixes for both commands" $ do
    news <- either (fail . show) pure (newsSubscription "SYN")
    press <- either (fail . show) pure (pressReleaseSubscription "SYN")
    let check command verb target = shouldBe (eitherDecodeStrict' (encodeCommand command))
          (Right (object ["type" .= String verb, "symbol" .= String target]))
    check (Subscribe news) "subscribe-news" "SYN"
    check (Unsubscribe news) "unsubscribe-news" "SYN"
    check (Subscribe press) "subscribe-pr" "SYN"
    check (Unsubscribe press) "unsubscribe-pr" "SYN"
    shouldBe (streamAccess (subscriptionFamily news)) PremiumNews
    shouldBe (streamAccess (subscriptionFamily press)) EnterprisePress
  it "preserves both numeric news identifiers, links and sparse fields" $ do
    case fmap frameEvent (decodeFrame "{\"type\":\"news\",\"data\":[{\"id\":9007199254740993,\"datetime\":0,\"related\":\"SYN\",\"headline\":\"Update\",\"url\":\"https://example.invalid/article\"},{\"urlId\":123,\"related\":\"SYN\",\"image\":null}]}") of
      Right (NewsBatch [a, b]) -> do
        shouldBe (newsId a) (Just 9007199254740993)
        shouldBe (newsTimestampSeconds a) (Just 0)
        shouldBe (newsUrl a) (Just "https://example.invalid/article")
        shouldBe (newsUrlId b) (Just 123)
        shouldBe (newsHeadline b) Nothing
        shouldBe (Fields.lookup "image" (newsFields b)) (Just Null)
      other -> expectationFailure (show other)
  it "accepts the pr tag and the documented news tag when release fields disambiguate it" $ do
    let fields = "\",\"data\":[{\"symbol\":\"SYN,OTHER\",\"fullText\":\"https://example.invalid/release\"}]}"
        parse tag = fmap frameEvent (decodeFrame ("{\"type\":\"" <> tag <> fields))
    shouldBe (parse "pr") (parse "news")
    case parse "news" of
      Right (PressReleaseBatch [row]) -> do
        shouldBe (pressFullTextUrl row) (Just "https://example.invalid/release")
        shouldBe (pressHeadline row) Nothing
      other -> expectationFailure (show other)
  it "keeps ambiguous news-tagged frames out of both typed batches" $ do
    let parse = fmap frameEvent . decodeFrame
    shouldBe (parse "{\"type\":\"news\",\"data\":[{\"headline\":\"shared\"}]}") (Right AmbiguousNews)
    shouldBe (parse "{\"type\":\"news\",\"data\":[{\"id\":1},{\"symbol\":\"SYN\"}]}") (Right AmbiguousNews)
    shouldBe (parse "{\"type\":\"news\",\"data\":[{\"id\":1,\"fullText\":\"https://example.invalid/\"}]}") (Right AmbiguousNews)
    shouldBe (parse "{\"type\":\"news\",\"data\":[{\"urlId\":\"wrong\"}]}") (Left InvalidFrameShape)
    shouldBe (parse "{\"type\":\"pr\",\"data\":[{\"datetime\":1.5}]}") (Left InvalidFrameShape)
