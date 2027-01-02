{-# LANGUAGE OverloadedStrings #-}

module FundDataSpec (fundDataSpec) where

import AdditionalViews (viewCase)
import Finnhub.FundData
import Test.Hspec

fundDataSpec :: Spec
fundDataSpec = describe "FundData result views" $ do
  viewCase "economic-calendar" economicCalendar
    "{\"economicCalendar\":[{\"actual\":0.125}],\"syntheticExtension\":null}" "{\"economicCalendar\":[]}" "{\"economicCalendar\":true}"
  viewCase "etfs-allocation" etfAllocation
    "{\"data\":{\"largeBlend\":0.125},\"syntheticExtension\":null}" "{\"data\":null}" "{\"data\":true}"
  viewCase "etfs-country-exposure" etfCountryExposure
    "{\"countryExposure\":[{\"country\":\"SYN\"}],\"syntheticExtension\":null}" "{\"countryExposure\":[]}" "{\"countryExposure\":true}"
  viewCase "etfs-profile" etfProfile
    "{\"profile\":{\"name\":\"SYN\"},\"syntheticExtension\":null}" "{\"profile\":null}" "{\"profile\":true}"
  viewCase "etfs-sector-exposure" etfSectorExposure
    "{\"sectorExposure\":[{\"industry\":\"SYN\"}],\"syntheticExtension\":null}" "{\"sectorExposure\":[]}" "{\"sectorExposure\":true}"
  viewCase "indices-constituents" indexConstituents
    "{\"constituents\":[\"SYN\"],\"syntheticExtension\":null}" "{\"constituents\":[]}" "{\"constituents\":true}"
  viewCase "mutual-fund-country-exposure" mutualFundCountryExposure
    "{\"countryExposure\":[{\"country\":\"SYN\"}],\"syntheticExtension\":null}" "{\"countryExposure\":[]}" "{\"countryExposure\":true}"
  viewCase "mutual-fund-eet" mutualFundEet
    "{\"data\":{\"SYN\":0},\"syntheticExtension\":null}" "{\"data\":null}" "{\"data\":true}"
  viewCase "mutual-fund-eet-pai" mutualFundEetPai
    "{\"data\":{\"SYN\":0},\"syntheticExtension\":null}" "{\"data\":null}" "{\"data\":true}"
  viewCase "mutual-fund-profile" mutualFundProfile
    "{\"profile\":{\"name\":\"SYN\"},\"syntheticExtension\":null}" "{\"profile\":null}" "{\"profile\":true}"
  viewCase "mutual-fund-sector-exposure" mutualFundSectorExposure
    "{\"sectorExposure\":[{\"sector\":\"SYN\"}],\"syntheticExtension\":null}" "{\"sectorExposure\":[]}" "{\"sectorExposure\":true}"
