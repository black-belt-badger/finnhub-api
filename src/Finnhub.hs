{-# LANGUAGE OverloadedStrings #-}

-- | Pure contracts for the Finnhub REST API. Construct an operation with
-- checked inputs, inspect its request, then supply a status and response body.
module Finnhub
  ( restPrefix
  , Operation
  , Request
  , requestContract
  , requestQuery
  , requestBody
  , describeRequest
  , interpretResponse
  , Contract (..)
  , Method (..)
  , ResponseKind (..)
  , Response (..)
  , ResponseError (..)
  , ValidationError (..)
  , Access (..)
  , Lifecycle (..)
  , supportedContracts
  , Symbol
  , symbol
  , Isin
  , isin
  , Cusip
  , cusip
  , CompanyIdentifier (..)
  , CompanyProfile (..)
  , companyProfile
  , Quote (..)
  , stockQuote
  , FilingFilter (..)
  , FilingOptions (..)
  , defaultFilingOptions
  , FilingSearch
  , filingSearch
  , FilingMatch (..)
  , SearchResults (..)
  , searchFilings
  , DocumentId
  , documentId
  , downloadFiling
  , RestEndpoint (..)
  , restEndpoints
  , restContract
  , restQueryParameters
  , restQueryRules
  , QueryParameter (..)
  , QueryKind (..)
  , QueryRule (..)
  , QueryValue (..)
  , restOperation
  , technicalIndicatorWithOptions
  , ChatMessage (..)
  , aiChat
  , searchInFiling
  , RestPayload
  , restPayloadJSON
  ) where

import Data.Aeson (Object, Value, object, parseJSON, withObject, (.:?), (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as Fields
import Data.Aeson.Types (Parser)
import Data.ByteString (ByteString)
import Data.Char (isAsciiUpper, isDigit)
import Data.Int (Int64)
import Data.List (nub)
import Data.Maybe (catMaybes)
import Data.Scientific (Scientific)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Calendar (Day)
import Finnhub.Internal.Bounds (positivePage)
import Finnhub.Internal.Operation
import Finnhub.Internal.Rest

-- | Path segments that precede every operation path.
restPrefix :: [Text]
restPrefix = ["api", "v1"]

newtype Symbol = Symbol Text
  deriving (Eq, Show)

newtype Isin = Isin Text
  deriving (Eq, Show)

newtype Cusip = Cusip Text
  deriving (Eq, Show)

newtype DocumentId = DocumentId Text
  deriving (Eq, Show)

symbol :: Text -> Either ValidationError Symbol
symbol = fmap Symbol . checkedText "symbol"

-- | Check the ISIN wire shape. This does not establish that an instrument exists.
isin :: Text -> Either ValidationError Isin
isin value = do
  clean <- checkedText "isin" value
  if Text.length clean == 12 && Text.all isAsciiUpper (Text.take 2 clean)
      && Text.all identifierCharacter (Text.drop 2 clean)
      && maybe False (isDigit . snd) (Text.unsnoc clean)
    then Right (Isin clean)
    else Left (InvalidInput "isin")

-- | Check the CUSIP wire shape, including its optional special characters.
cusip :: Text -> Either ValidationError Cusip
cusip value = do
  clean <- checkedText "cusip" value
  if Text.length clean == 9
      && Text.all (\c -> identifierCharacter c || c `elem` ("*@#" :: String)) clean
      && maybe False (isDigit . snd) (Text.unsnoc clean)
    then Right (Cusip clean)
    else Left (InvalidInput "cusip")

identifierCharacter :: Char -> Bool
identifierCharacter c = isAsciiUpper c || isDigit c

documentId :: Text -> Either ValidationError DocumentId
documentId = fmap DocumentId . checkedText "documentId"

data CompanyIdentifier = BySymbol Symbol | ByIsin Isin | ByCusip Cusip
  deriving (Eq, Show)

data CompanyProfile = CompanyProfile
  { profileTicker :: Maybe Text
  , profileName :: Maybe Text
  , profileCountry :: Maybe Text
  , profileCurrency :: Maybe Text
  , profileExchange :: Maybe Text
  , profileListingDate :: Maybe Text
  , profileMarketCapitalizationMillions :: Maybe Scientific
  , profileSharesOutstandingMillions :: Maybe Scientific
  , profileLogoUrl :: Maybe Text
  , profilePhone :: Maybe Text
  , profileWebsite :: Maybe Text
  , profileIndustry :: Maybe Text
  } deriving (Eq, Show)

companyProfile :: CompanyIdentifier -> Operation CompanyProfile
companyProfile key = jsonOperation profileContract [query] Nothing $
  withObject "company profile" $ \fields -> do
    profile <- CompanyProfile
      <$> fields .:? "ticker" <*> fields .:? "name" <*> fields .:? "country"
      <*> fields .:? "currency" <*> fields .:? "exchange" <*> fields .:? "ipo"
      <*> fields .:? "marketCapitalization" <*> fields .:? "shareOutstanding"
      <*> fields .:? "logo" <*> fields .:? "phone" <*> fields .:? "weburl"
      <*> fields .:? "finnhubIndustry"
    let hasValue = or
          [ any (/= Nothing)
              [ profileTicker profile, profileName profile, profileCountry profile
              , profileCurrency profile, profileExchange profile, profileListingDate profile
              , profileLogoUrl profile, profilePhone profile, profileWebsite profile
              , profileIndustry profile
              ]
          , profileMarketCapitalizationMillions profile /= Nothing
          , profileSharesOutstandingMillions profile /= Nothing
          ]
    pure (if hasValue then Observed profile else Inconclusive)
  where
    query = case key of
      BySymbol (Symbol value) -> ("symbol", value)
      ByIsin (Isin value) -> ("isin", value)
      ByCusip (Cusip value) -> ("cusip", value)

data Quote = Quote
  { quoteCurrentPrice :: Scientific
  , quoteOpenPrice :: Maybe Scientific
  , quoteHighPrice :: Maybe Scientific
  , quoteLowPrice :: Maybe Scientific
  , quotePreviousClose :: Maybe Scientific
  , quoteChange :: Maybe Scientific
  , quotePercentChange :: Maybe Scientific
  , quoteTimestampSeconds :: Maybe Int64
  } deriving (Eq, Show)

stockQuote :: Symbol -> Operation Quote
stockQuote (Symbol value) =
  jsonOperation quoteContract [("symbol", value)] Nothing $
    withObject "quote" $ \fields -> do
      current <- fields .:? "c"
      opening <- fields .:? "o"
      high <- fields .:? "h"
      low <- fields .:? "l"
      previous <- fields .:? "pc"
      change <- fields .:? "d"
      percent <- fields .:? "dp"
      timestamp <- fields .:? "t"
      pure $ case current of
        Nothing -> Inconclusive
        Just price -> Observed (Quote price opening high low previous change percent timestamp)

data FilingFilter
  = FilterIsins | FilterCusips | FilterCiks | FilterSedarIds | FilterChIds
  | FilterSymbols | FilterSedols | FilterSources | FilterForms | FilterGics
  | FilterNaics | FilterExhibits | FilterExchanges | FilterCountries | FilterActs
  | FilterCaps
  deriving (Eq, Show)

-- | Filters preserve input order within each list. Omitted options are
-- absent from the request body. Each list must contain at least one value.
data FilingOptions = FilingOptions
  { filingFilters :: [(FilingFilter, [Text])]
  , filingFromDate :: Maybe Day
  , filingToDate :: Maybe Day
  , filingPage :: Maybe Int
  , filingSort :: Maybe Text
  , filingHighlighted :: Maybe Bool
  } deriving (Eq, Show)

defaultFilingOptions :: FilingOptions
defaultFilingOptions = FilingOptions [] Nothing Nothing Nothing Nothing Nothing

newtype FilingSearch = FilingSearch Value
  deriving (Eq, Show)

filingSearch :: Text -> FilingOptions -> Either ValidationError FilingSearch
filingSearch searchTerm opts = do
  query <- checkedText "query" searchTerm
  filters <- traverse filingFilterPair (filingFilters opts)
  let names = map fst filters
  if length names /= length (nub names)
    then Left (DuplicateInput "filingFilters")
    else pure ()
  from <- traverse (wireDate "fromDate") (filingFromDate opts)
  to <- traverse (wireDate "toDate") (filingToDate opts)
  case (filingFromDate opts, filingToDate opts) of
    (Just a, Just b) | a > b -> Left ReversedDates
    _ -> pure ()
  page <- traverse checkedPage (filingPage opts)
  sorting <- traverse (checkedText "sort") (filingSort opts)
  pure $ FilingSearch $ object $
    ("query" .= query) : map (\(name, value) -> Key.fromText name .= value) filters
      ++ catMaybes
        [ ("fromDate" .=) <$> from
        , ("toDate" .=) <$> to
        , ("page" .=) . show <$> page
        , ("sort" .=) <$> sorting
        , ("highlighted" .=) <$> filingHighlighted opts
        ]

checkedPage :: Int -> Either ValidationError Int
checkedPage page = maybe (Left (InvalidInput "page")) Right (positivePage page)

filingFilterPair :: (FilingFilter, [Text]) -> Either ValidationError (Text, Text)
filingFilterPair (kind, values) = do
  let (key, limited) = filingFilterKey kind
  if null values then Left (BlankInput key) else pure ()
  if limited && length (take 51 values) > 50 then Left (TooManyValues key) else pure ()
  checked <- traverse (checkedText key) values
  if any (Text.any (== ',')) checked
    then Left (InvalidInput key)
    else Right (key, Text.intercalate "," checked)

filingFilterKey :: FilingFilter -> (Text, Bool)
filingFilterKey key = case key of
  FilterIsins -> ("isins", True)
  FilterCusips -> ("cusips", True)
  FilterCiks -> ("ciks", True)
  FilterSedarIds -> ("sedarIds", True)
  FilterChIds -> ("chIds", True)
  FilterSymbols -> ("symbols", True)
  FilterSedols -> ("sedols", True)
  FilterSources -> ("sources", True)
  FilterForms -> ("forms", True)
  FilterGics -> ("gics", True)
  FilterNaics -> ("naics", True)
  FilterExhibits -> ("exhibits", True)
  FilterExchanges -> ("exchanges", True)
  FilterCountries -> ("countries", True)
  FilterActs -> ("acts", False)
  FilterCaps -> ("caps", False)

data FilingMatch = FilingMatch
  { filingId :: Maybe Text
  , filingTitle :: Maybe Text
  , filerId :: Maybe Text
  , filerName :: Maybe Text
  , filingSymbols :: Maybe [Text]
  , filingForm :: Maybe Text
  , filingSource :: Maybe Text
  , filingAcceptanceDate :: Maybe Text
  , filingFiledDate :: Maybe Text
  , filingReportDate :: Maybe Text
  , filingAmendment :: Maybe Bool
  , filingPageCount :: Maybe Int64
  , filingDocumentCount :: Maybe Int64
  } deriving (Eq, Show)

data SearchResults = SearchResults
  { searchMatchCount :: Maybe Int64
  , searchElapsedMilliseconds :: Maybe Int64
  , searchPage :: Maybe Int64
  , searchMatches :: Maybe [FilingMatch]
  } deriving (Eq, Show)

searchFilings :: FilingSearch -> Operation SearchResults
searchFilings (FilingSearch body) =
  checkedJsonOperation (uniqueJsonMembers filingMember) searchContract [] (Just body) $
    withObject "filing search results" $ \fields -> do
      matches <- traverse (traverse parseMatch) =<< fields .:? "filings"
      count <- fields .:? "count"
      elapsed <- fields .:? "took"
      page <- fields .:? "page"
      let results = SearchResults count elapsed page matches
      pure $ case matches of
        Just [] -> ExplicitNoData results
        Just xs | any meaningfulFiling xs -> Observed results
        _ | any (/= Nothing) [count, elapsed, page] -> InconclusiveWith results
        _ -> Inconclusive
  where
    filingMember [] key = key == "filings"
    filingMember [Element, Member "filings"] key = key == "symbol" || key == "symbols"
    filingMember _ _ = False
    parseMatch = withObject "filing match" $ \fields ->
      FilingMatch <$> fields .:? "filingId" <*> fields .:? "title"
        <*> fields .:? "filerId" <*> fields .:? "name" <*> parseFilingSymbols fields
        <*> fields .:? "form" <*> fields .:? "source" <*> fields .:? "acceptanceDate"
        <*> fields .:? "filedDate" <*> fields .:? "reportDate" <*> fields .:? "amend"
        <*> fields .:? "pageCount" <*> fields .:? "documentCount"
    meaningfulFiling result =
      any (/= Nothing)
        [ filingId result, filingTitle result, filerId result, filerName result
        , filingForm result, filingSource result, filingAcceptanceDate result
        , filingFiledDate result, filingReportDate result
        ]
      || filingSymbols result /= Nothing || filingAmendment result /= Nothing
      || filingPageCount result /= Nothing || filingDocumentCount result /= Nothing

parseFilingSymbols :: Object -> Parser (Maybe [Text])
parseFilingSymbols fields = do
  plural <- traverse parseJSON (Fields.lookup "symbols" fields)
  singular <- traverse parseJSON (Fields.lookup "symbol" fields)
  case (plural, singular) of
    (Nothing, _) -> pure ((: []) <$> singular)
    (Just symbols, Just symbolValue) | symbols /= [symbolValue] ->
      fail "symbol and symbols disagree"
    _ -> pure plural

-- | Interpret a complete document supplied with HTTP 200. Other statuses
-- are classified without inspecting the body.
downloadFiling :: DocumentId -> Operation ByteString
downloadFiling (DocumentId value) = opaqueOperation downloadContract [("documentId", value)]

supportedContracts :: [Contract]
supportedContracts =
  [profileContract, quoteContract, searchContract, downloadContract]
    ++ map restContract restEndpoints ++ additionalPostContracts

profileContract, quoteContract, searchContract, downloadContract :: Contract
profileContract = listedContract "company-profile2" GET ["stock", "profile2"] "Stock Fundamentals" JSON FreeWithinLimits
quoteContract = listedContract "quote" GET ["quote"] "Stock Price" JSON AccessUnconfirmed
searchContract = listedContract "global-filings-search" POST ["global-filings", "search"] "Global Filings Search" JSON Paid
downloadContract = listedContract "global-filings-download" GET ["global-filings", "download"] "Global Filings Search" Opaque Paid

listedContract :: Text -> Method -> [Text] -> Text -> ResponseKind -> Access -> Contract
listedContract name verb route category kind tier =
  Contract name verb route category kind tier Listed
    ("https://finnhub.io/docs/api/" <> name) "2027-01-01"
    "Offline contracts and synthetic fixtures" "Unverified"
