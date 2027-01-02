{-# LANGUAGE OverloadedStrings #-}

module CompanyDataSpec (companyDataSpec) where

import AdditionalViews (viewCase)
import Finnhub.CompanyData
import Test.Hspec

companyDataSpec :: Spec
companyDataSpec = describe "CompanyData result views" $ do
  viewCase "company-executive" companyExecutives
    "{\"executive\":[{\"name\":\"SYN\"}],\"syntheticExtension\":null}" "{\"executive\":[]}" "{\"executive\":true}"
  viewCase "filings-sentiment" filingsSentiment
    "{\"sentiment\":{\"negative\":0.125},\"syntheticExtension\":null}" "{\"sentiment\":null}" "{\"sentiment\":true}"
  viewCase "fund-ownership" fundOwnership
    "{\"ownership\":[{\"name\":\"SYN\"}],\"syntheticExtension\":null}" "{\"ownership\":[]}" "{\"ownership\":true}"
  viewCase "historical-employee-count" historicalEmployeeCount
    "{\"data\":[{\"atDate\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "historical-market-cap" historicalMarketCap
    "{\"data\":[{\"atDate\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "institutional-profile" institutionalProfile
    "{\"data\":[{\"cik\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "isin-change" isinChanges
    "{\"data\":[{\"atDate\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "news-sentiment" newsSentiment
    "{\"sentiment\":{\"bearishPercent\":0.125},\"syntheticExtension\":null}" "{\"sentiment\":null}" "{\"sentiment\":true}"
  viewCase "ownership" stockOwnership
    "{\"ownership\":[{\"name\":\"SYN\"}],\"syntheticExtension\":null}" "{\"ownership\":[]}" "{\"ownership\":true}"
  viewCase "press-releases" pressReleases
    "{\"majorDevelopment\":[{\"symbol\":\"SYN\"}],\"syntheticExtension\":null}" "{\"majorDevelopment\":[]}" "{\"majorDevelopment\":true}"
  viewCase "price-metrics" priceMetrics
    "{\"data\":{\"SYN\":0},\"syntheticExtension\":null}" "{\"data\":null}" "{\"data\":true}"
  viewCase "revenue-breakdown" revenueBreakdown
    "{\"data\":[{\"accessNumber\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "sector-metric" sectorMetrics
    "{\"data\":[{\"sector\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
  viewCase "similarity-index" similarityIndex
    "{\"similarity\":[{\"cik\":\"SYN\"}],\"syntheticExtension\":null}" "{\"similarity\":[]}" "{\"similarity\":true}"
  viewCase "stock-dividends" stockDividends
    "[{\"amount\":0.125,\"syntheticExtension\":null}]" "[]" "[{\"amount\":true}]"
  viewCase "symbol-change" symbolChanges
    "{\"data\":[{\"atDate\":\"SYN\"}],\"syntheticExtension\":null}" "{\"data\":[]}" "{\"data\":true}"
