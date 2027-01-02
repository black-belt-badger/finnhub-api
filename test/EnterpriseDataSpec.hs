{-# LANGUAGE OverloadedStrings #-}

module EnterpriseDataSpec (enterpriseDataSpec) where

import AdditionalViews (postViewCase, viewCase)
import qualified Finnhub as F
import Finnhub.EnterpriseData
import Finnhub.Typed (typedValue)
import Test.Hspec

enterpriseDataSpec :: Spec
enterpriseDataSpec = describe "EnterpriseData result views" $ do
  postViewCase "ai-chat" (chatResponse [F.ChatMessage "user" "Synthetic question"])
    "{\"content\":\"SYN\",\"widgets\":[\"note\",{\"synthetic\":true}],\"relatedQueries\":[{\"synthetic\":1},\"note\"]}" "{\"content\":null}" "{\"content\":\"SYN\",\"widgets\":[false]}"
  viewCase "airline-price-index" airlinePriceIndex
    "{\"data\":[{\"date\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "bank-branch" bankBranches
    "{\"data\":[{\"branchId\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "company-earnings-quality-score" earningsQuality
    "{\"data\":[{\"period\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "company-esg-score" esgScore
    "{\"totalESGScore\":0.125,\"syntheticExtension\":null}" "{\"totalESGScore\":null}" "{\"totalESGScore\":true}"
  viewCase "company-historical-esg-score" historicalEsgScores
    "{\"data\":[{\"totalESGScore\":0.125}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "congressional-trading" congressionalTrading
    "{\"data\":[{\"amountFrom\":0.125}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "covid-19" covidUs
    "[{\"state\":\"SYN\",\"syntheticExtension\":null}]" "[]" "[{\"state\":true}]"
  viewCase "earnings-call-live" earningsCallLive
    "{\"event\":[{\"symbol\":\"SYN\"}],\"syntheticExtension\":null}" "{\"event\":[]}" "{\"event\":true}"
  viewCase "investment-themes" investmentThemes
    "{\"data\":[{\"symbol\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "newsroom" newsroom
    "{\"data\":[{\"atDate\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "revenue-breakdown2" revenueBreakdownKpi
    "{\"data\":{\"SYN\":0},\"syntheticExtension\":null}" "{\"data\":null}" "{\"data\":true}"
  viewCase "social-sentiment" socialSentiment
    "{\"data\":[{\"mention\":12}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "stock-presentation" stockPresentations
    "{\"res\":[{\"quarter\":4}],\"syntheticExtension\":null}" "{\"res\":[]}" "{\"res\":true}"
  viewCase "supply-chain-relationships" supplyChain
    "{\"data\":[{\"symbol\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "transcripts" callTranscript
    "{\"transcript\":[{\"name\":\"SYN\"}],\"syntheticExtension\":null}" "{\"transcript\":[]}" "{\"transcript\":true}"
  viewCase "transcripts-list" transcriptList
    "{\"transcripts\":[{\"id\":\"SYN\"}],\"syntheticExtension\":null}" "{\"transcripts\":[]}" "{\"transcripts\":true}"
  viewCase "global-filings-search-filter" filingFilterOptions
    "[{\"name\":\"SYN\"}]" "[]" "[{\"name\":false}]"
  viewCase "international-filings" internationalFilings
    "[{\"title\":\"SYN\",\"syntheticExtension\":null}]" "[]" "[{\"title\":true}]"
  postViewCase "search-in-filing" (filingExcerptSearch "cash" "SYN")
    "{\"documents\":[{\"documentId\":\"SYN\",\"excerpts\":[{\"text\":\"synthetic\"}]}],\"syntheticExtension\":null}" "{\"documents\":[]}" "{\"documents\":true}"
  it "accepts the documented filter list example and keeps the conflicting singleton outside the contract" $ do
    operation <- either (fail . show) pure $ filingFilterOptions [("field", F.QueryText "forms")]
    case F.interpretResponse operation 200 "[{\"id\":\"SYN\",\"name\":\"Synthetic form\"}]" of
      Right (F.Observed result) ->
        map filingFilterOptionId (typedValue result) `shouldBe` [Just "SYN"]
      other -> expectationFailure (show other)
    case F.interpretResponse operation 200 "{\"id\":\"SYN\"}" of
      Left (F.ResponseShapeMismatch _) -> pure ()
      other -> expectationFailure (show other)
