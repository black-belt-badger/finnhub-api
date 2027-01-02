{-# LANGUAGE OverloadedStrings #-}

module CoverageSpec (coverageSpec) where

import Data.Aeson (Value, eitherDecodeStrict')
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Finnhub
import qualified Finnhub.Client as HTTP
import Finnhub.Stream
import Test.Hspec

data Row = Row T.Text T.Text T.Text T.Text T.Text T.Text T.Text T.Text T.Text
  deriving (Show)

readRow :: T.Text -> IO Row
readRow line = case T.splitOn "\t" line of
  [identifier, verb, path, menu, premium, tier, args, wire, view] ->
    pure (Row identifier verb path menu premium tier args wire view)
  _ -> fail ("Invalid Finnhub coverage row: " ++ T.unpack line)

coverageSpec :: Spec
coverageSpec = describe "pinned Finnhub coverage" $ do
  it "reconciles all published method/path pairs and reviewed access against the public catalog" $ do
    rows <- T.readFile "test/fixtures/finnhub-swagger-coverage.tsv" >>= traverse readRow . T.lines
    let published (Row identifier verb path menu _ tier _ wire _) =
          (identifier, verb, path, menu, tier, wire)
        actual contract =
          ( operationId contract, T.pack (show (method contract))
          , "/" <> T.intercalate "/" (pathSegments contract)
          , T.pack (show (lifecycle contract)), T.pack (show (access contract))
          , scope contract
          )
        scope contract
          | contract `elem` HTTP.supportedHttpContracts = "ordinary client"
          | contract `elem` HTTP.supportedLocalContracts = "extended loopback"
          | access contract == ApprovalRequired = "explicit local opt-in"
          | otherwise = "pure only"
        count pick value = length (filter ((== value) . pick) rows)
    sort (map actual supportedContracts) `shouldBe` sort (map published rows)
    length rows `shouldBe` 117
    count (\(Row _ _ _ menu _ _ _ _ _) -> menu) "Listed" `shouldBe` 115
    count (\(Row _ _ _ _ premium _ _ _ _) -> premium) "premium" `shouldBe` 88
    count (\(Row _ _ _ _ _ _ _ _ view) -> view) "validated JSON" `shouldBe` 47
    count (\(Row _ _ _ _ _ _ _ _ view) -> view) "dedicated view" `shouldBe` 69
    count (\(Row _ _ _ _ _ _ _ _ view) -> view) "opaque bytes" `shouldBe` 1

  it "matches the six published command actions using an independent symbol" $ do
    let check builder subscribeVerb unsubscribeVerb = do
          subscription <- either (fail . show) pure (builder "PIN")
          (eitherDecodeStrict' (encodeCommand (Subscribe subscription)) :: Either String Value)
            `shouldBe` eitherDecodeStrict' subscribeVerb
          (eitherDecodeStrict' (encodeCommand (Unsubscribe subscription)) :: Either String Value)
            `shouldBe` eitherDecodeStrict' unsubscribeVerb
    check tradeSubscription
      "{\"symbol\":\"PIN\",\"type\":\"subscribe\"}" "{\"symbol\":\"PIN\",\"type\":\"unsubscribe\"}"
    check newsSubscription
      "{\"symbol\":\"PIN\",\"type\":\"subscribe-news\"}" "{\"symbol\":\"PIN\",\"type\":\"unsubscribe-news\"}"
    check pressReleaseSubscription
      "{\"symbol\":\"PIN\",\"type\":\"subscribe-pr\"}" "{\"symbol\":\"PIN\",\"type\":\"unsubscribe-pr\"}"
