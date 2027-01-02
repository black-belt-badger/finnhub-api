-- | Continuation for Global Filings Search.
module Finnhub.Filings (FilingPageError (..), nextFilingPage) where

import Data.Int (Int64)
import Finnhub (Response (..), SearchResults (..))

data FilingPageError = InvalidProgress | UnexpectedPage | InconclusivePage | InconsistentTotal | PageOverflow
  deriving (Eq, Show)

-- | Return the next page number after an explicit request. Pass the count of
-- matches accepted before the current page. An empty page ends the search.
-- A full-looking page with incomplete metadata requires a caller decision.
-- Each next page is a new POST initiated by the caller.
nextFilingPage :: Int -> Int64 -> Response SearchResults -> Either FilingPageError (Maybe Int)
nextFilingPage requested seen response
  | requested < 1 || seen < 0 = Left InvalidProgress
  | otherwise = case response of
      ExplicitNoData page
        | maybe False (/= fromIntegral requested) (searchPage page) -> Left UnexpectedPage
        | otherwise -> Right Nothing
      Observed page
        | maybe False (/= fromIntegral requested) (searchPage page) -> Left UnexpectedPage
        | Just current <- searchPage page
        , Just total <- searchMatchCount page
        , Just matches <- searchMatches page ->
            let accepted = toInteger seen + toInteger (length matches)
            in case compare accepted (toInteger total) of
              GT -> Left InconsistentTotal
              EQ -> Right Nothing
              LT | current == fromIntegral (maxBound :: Int) -> Left PageOverflow
                 | otherwise -> Right (Just (requested + 1))
      _ -> Left InconclusivePage
