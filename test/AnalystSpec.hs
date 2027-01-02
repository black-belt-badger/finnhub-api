{-# LANGUAGE OverloadedStrings #-}

module AnalystSpec (analystSpec) where

import AdditionalViews (viewCase)
import Finnhub.Analyst
import Test.Hspec

analystSpec :: Spec
analystSpec = describe "Analyst result views" $ do
  viewCase "price-target" priceTarget
    "{\"targetMean\":0.125,\"syntheticExtension\":null}" "{\"targetMean\":null}" "{\"targetMean\":true}"
  viewCase "historical-price-target" historicalPriceTargets
    "{\"data\":[{\"symbol\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "upgrade-downgrade" analystRevisions
    "[{\"gradeTime\":1700000000000,\"syntheticExtension\":null}]" "[]" "[{\"gradeTime\":true}]"
  viewCase "company-revenue-estimates" (analystEstimates Revenue)
    "{\"data\":[{\"revenueAvg\":0,\"revenueLow\":null,\"revenueHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"revenueAvg\":true}]}"
  viewCase "company-ebitda-estimates" (analystEstimates EBITDA)
    "{\"data\":[{\"ebitdaAvg\":0,\"ebitdaLow\":null,\"ebitdaHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"ebitdaAvg\":true}]}"
  viewCase "company-ebit-estimates" (analystEstimates EBIT)
    "{\"data\":[{\"ebitAvg\":0,\"ebitLow\":null,\"ebitHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"ebitAvg\":true}]}"
  viewCase "company-net-income-estimates" (analystEstimates NetIncome)
    "{\"data\":[{\"netIncomeAvg\":0,\"netIncomeLow\":null,\"netIncomeHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"netIncomeAvg\":true}]}"
  viewCase "company-pretax-income-estimates" (analystEstimates PretaxIncome)
    "{\"data\":[{\"pretaxIncomeAvg\":0,\"pretaxIncomeLow\":null,\"pretaxIncomeHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"pretaxIncomeAvg\":true}]}"
  viewCase "company-gross-income-estimates" (analystEstimates GrossIncome)
    "{\"data\":[{\"grossIncomeAvg\":0,\"grossIncomeLow\":null,\"grossIncomeHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"grossIncomeAvg\":true}]}"
  viewCase "company-dps-estimates" (analystEstimates DividendPerShare)
    "{\"data\":[{\"dpsAvg\":0,\"dpsLow\":null,\"dpsHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"dpsAvg\":true}]}"
  viewCase "company-fcf-estimates" (analystEstimates FreeCashFlow)
    "{\"data\":[{\"fcfAvg\":0,\"fcfLow\":null,\"fcfHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"fcfAvg\":true}]}"
  viewCase "company-capex-estimates" (analystEstimates CapitalExpenditure)
    "{\"data\":[{\"capexAvg\":0,\"capexLow\":null,\"capexHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"capexAvg\":true}]}"
  viewCase "company-ocf-estimates" (analystEstimates OperatingCashFlow)
    "{\"data\":[{\"ocfAvg\":0,\"ocfLow\":null,\"ocfHigh\":0.125,\"numberAnalysts\":2,\"quarter\":4,\"period\":\"2027-01-02\"}]}" "{\"data\":[]}" "{\"data\":[{\"ocfAvg\":true}]}"
