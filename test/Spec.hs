{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (forM_)
import Data.Aeson (Value (..), encode, object, toJSON, (.=))
import Data.Aeson.Key (Key)
import qualified Data.ByteString as Bytes
import qualified Data.ByteString.Lazy as LazyBytes
import Data.Either (isLeft)
import Data.Text (Text)
import Data.Time.Calendar (fromGregorian)
import Finnhub
import AccountRehearsalSpec (accountRehearsalSpec)
import AccountScopeSpec (accountScopeSpec)
import VerificationSpec (verificationSpec)
import EnterpriseSpec (enterpriseSpec)
import FilingsSpec (filingsSpec)
import FundsSpec (fundsSpec)
import PricesSpec (pricesSpec)
import Replay (alternativeIds, financialIds, fundIds, localGetReplay, priceIds, replaySpec)
import StatementsSpec (statementsSpec)
import MarketDataSpec (marketDataSpec)
import AnalystSpec (analystSpec)
import CompanyDataSpec (companyDataSpec)
import FundDataSpec (fundDataSpec)
import EnterpriseDataSpec (enterpriseDataSpec)
import CoverageSpec (coverageSpec)
import ReferenceListsSpec (referenceListsSpec)
import RepresentationsSpec (representationsSpec)
import StreamSpec (streamSpec)
import Test.Hspec
import Test.Hspec.Runner (Config (configFailOnPending), defaultConfig, hspecWith)
import Test.QuickCheck (Property, property, (==>), (===))
import Traceability (traceabilitySpec)
import TypedSpec (typedSpec)

main :: IO ()
main = hspecWith defaultConfig { configFailOnPending = True } $
  contracts >> traceabilitySpec contracts

contracts :: Spec
contracts = do
  replaySpec
  localGetReplay (priceIds ++ financialIds ++ fundIds ++ alternativeIds ++ ["global-filings-search-filter"])
  pricesSpec
  statementsSpec
  fundsSpec
  enterpriseSpec
  filingsSpec
  accountRehearsalSpec
  accountScopeSpec
  verificationSpec
  coverageSpec
  enterpriseDataSpec
  fundDataSpec
  companyDataSpec
  analystSpec
  marketDataSpec
  referenceListsSpec
  representationsSpec
  streamSpec
  typedSpec
  describe "company-profile2" $ do
    it "keeps exactly one raw identifier" $ do
      ticker <- checked (symbol "SYN/TH")
      international <- checked (isin "US0000000001")
      domestic <- checked (cusip "000000001")
      let query = requestQuery . describeRequest . companyProfile
      query (BySymbol ticker) `shouldBe` [("symbol", "SYN/TH")]
      query (ByIsin international) `shouldBe` [("isin", "US0000000001")]
      query (ByCusip domestic) `shouldBe` [("cusip", "000000001")]
      isin "US0000" `shouldBe` Left (InvalidInput "isin")
      cusip "AA-" `shouldBe` Left (InvalidInput "cusip")
    it "retains zero capitalization and absent name" $ do
      ticker <- checked (symbol "SYNTH")
      let operation = companyProfile (BySymbol ticker)
      case interpretResponse operation 200 "{\"ticker\":\"SYNTH\",\"marketCapitalization\":0}" of
        Right (Observed profile) -> do
          profileTicker profile `shouldBe` Just "SYNTH"
          profileMarketCapitalizationMillions profile `shouldBe` Just 0
          profileName profile `shouldBe` Nothing
        other -> expectationFailure (show other)
      interpretResponse operation 200 "{\"ticker\":false}" `shouldSatisfy` isShapeFailure
      statusCases operation
      sparseAndErrorCases operation
  describe "quote" $ do
    it "FH-API-001.r1 preserves raw query values and rejects blank or padded input" $ do
      ticker <- checked (symbol "SYN% TH/&+β")
      requestQuery (describeRequest (stockQuote ticker)) `shouldBe` [("symbol", "SYN% TH/&+β")]
      symbol " " `shouldBe` Left (BlankInput "symbol")
      symbol " SYN" `shouldBe` Left (SurroundingWhitespace "symbol")
      symbol "SYN\tTH" `shouldBe` Left (ControlCharacter "symbol")
    it "FH-API-002.r1 classifies status before malformed JSON" $ do
      ticker <- checked (symbol "SYNTH")
      let operation = stockQuote ticker
      statusCases operation
      interpretResponse operation 200 "{" `shouldSatisfy` isMalformed
    it "FH-API-003.r1 preserves decimal values, optional changes, and timestamp seconds" $ do
      ticker <- checked (symbol "SYNTH")
      let operation = stockQuote ticker
      case interpretResponse operation 200 "{\"c\":2.1234567890123456789,\"t\":1700000000,\"d\":null,\"dp\":0}" of
        Right (Observed quote) -> do
          quoteCurrentPrice quote `shouldBe` 2.1234567890123456789
          quoteTimestampSeconds quote `shouldBe` Just 1700000000
          quoteChange quote `shouldBe` Nothing
          quotePercentChange quote `shouldBe` Just 0
        other -> expectationFailure (show other)
      interpretResponse operation 200 "{\"c\":12,\"t\":\"1\"}" `shouldSatisfy` isShapeFailure
      interpretResponse operation 200 "{\"c\":12,\"d\":\"1\"}" `shouldSatisfy` isShapeFailure
    it "FH-API-004.r1 detects recognized provider errors before the success parser" $ do
      ticker <- checked (symbol "SYNTH")
      interpretResponse (stockQuote ticker) 200 "{\"error\":{\"code\":9},\"c\":\"bad\"}"
        `shouldSatisfy` isProviderFailure
    it "FH-API-005.r1 requires a typed price observation and preserves numeric zero" $ do
      ticker <- checked (symbol "SYNTH")
      let operation = stockQuote ticker
      sparseAndErrorCases operation
      interpretResponse operation 200 "{\"c\":null}" `shouldBe` Right Inconclusive
      interpretResponse operation 200 "{\"c\":\"0\"}" `shouldSatisfy` isShapeFailure
      case interpretResponse operation 200 "{\"c\":0}" of
        Right (Observed quote) -> do
          quoteCurrentPrice quote `shouldBe` 0
          quoteTimestampSeconds quote `shouldBe` Nothing
        other -> expectationFailure (show other)
  describe "global-filings-search" $ do
    it "constructs an ordered filter, an explicit false flag and a string page" $ do
      search <- checked $ filingSearch "synthetic & debt" defaultFilingOptions
        { filingPage = Just 2
        , filingHighlighted = Just False
        , filingFilters = [(FilterSymbols, ["SYN2", "SYN1"])]
        , filingFromDate = Just (fromGregorian 2026 1 4)
        }
      let request = describeRequest (searchFilings search)
      method (requestContract request) `shouldBe` POST
      requestQuery request `shouldBe` []
      requestBody request `shouldBe` Just (object
        ["query" .= ("synthetic & debt" :: Text), "symbols" .= ("SYN2,SYN1" :: Text)
        ,"highlighted" .= False, "page" .= ("2" :: Text), "fromDate" .= ("2026-01-04" :: Text)])
      omitted <- checked (filingSearch "synthetic" defaultFilingOptions)
      requestBody (describeRequest (searchFilings omitted)) `shouldBe`
        Just (object ["query" .= ("synthetic" :: Text)])
    it "rejects a missing query, a page below one, duplicate filters and reversed dates" $ do
      filingSearch "" defaultFilingOptions `shouldBe` Left (BlankInput "query")
      filingSearch "synthetic" defaultFilingOptions { filingPage = Just 0 } `shouldBe`
        Left (InvalidInput "page")
      filingSearch "synthetic" defaultFilingOptions
        { filingFilters = [(FilterSymbols, ["A"]), (FilterSymbols, ["B"])] } `shouldBe`
        Left (DuplicateInput "filingFilters")
      filingSearch "synthetic" defaultFilingOptions
        { filingFromDate = Just (fromGregorian 2026 2 2), filingToDate = Just (fromGregorian 2026 2 1) }
        `shouldBe` Left ReversedDates
    it "FH-API-008.r1 retains inconclusive metadata and distinguishes an empty page" $ do
      search <- checked (filingSearch "synthetic" defaultFilingOptions)
      let operation = searchFilings search
      statusCases operation
      sparseAndErrorCases operation
      interpretResponse operation 200 "{\"count\":0,\"took\":11,\"page\":2,\"filings\":[]}"
        `shouldBe` Right (ExplicitNoData (SearchResults (Just 0) (Just 11) (Just 2) (Just [])))
      let metadata = Right (InconclusiveWith (SearchResults (Just 3) (Just 5) (Just 1) Nothing))
      interpretResponse operation 200 "{\"count\":3,\"took\":5,\"page\":1}" `shouldBe` metadata
      interpretResponse operation 200 "{\"count\":3,\"took\":5,\"page\":1,\"filings\":null}"
        `shouldBe` metadata
      interpretResponse operation 200 "{\"filings\":{}}" `shouldSatisfy` isShapeFailure
      interpretResponse operation 200 "{\"took\":\"5\"}" `shouldSatisfy` isShapeFailure
      case interpretResponse operation 200 "{\"filings\":[{\"filingId\":\"second\"},{\"filingId\":\"first\"}]}" of
        Right (Observed result) -> fmap (map filingId) (searchMatches result)
          `shouldBe` Just [Just "second", Just "first"]
        other -> expectationFailure (show other)
    it "FH-API-007.r1 normalizes only well-typed and agreeing symbol members" $ do
      search <- checked (filingSearch "synthetic" defaultFilingOptions)
      let decode = interpretResponse (searchFilings search) 200
      case decode "{\"filings\":[{\"filingId\":\"a\",\"symbols\":[\"B\",\"A\"]},{\"filingId\":\"b\",\"symbol\":\"A\"},{\"filingId\":\"c\",\"symbols\":[\"A\"],\"symbol\":\"A\"},{\"filingId\":\"d\"},{\"filingId\":\"e\",\"symbols\":[]}]}" of
        Right (Observed result) ->
          fmap (map filingSymbols) (searchMatches result)
            `shouldBe` Just [Just ["B","A"], Just ["A"], Just ["A"], Nothing, Just []]
        other -> expectationFailure (show other)
      forM_
        [ "{\"filings\":[{\"symbols\":null}]}"
        , "{\"filings\":[{\"symbol\":null}]}"
        , "{\"filings\":[{\"symbols\":\"A\"}]}"
        , "{\"filings\":[{\"symbol\":[\"A\"]}]}"
        , "{\"filings\":[{\"symbols\":[\"A\",1]}]}"
        , "{\"filings\":[{\"symbols\":[],\"symbol\":\"A\"}]}"
        , "{\"filings\":[{\"symbols\":[\"A\"],\"symb\\u006fls\":[\"B\"]}]}"
        , "{\"filings\":[{\"symbol\":\"A\",\"symbol\":\"B\"}]}"
        ] $ \bytes -> decode bytes `shouldSatisfy` isShapeFailure
  describe "global-filings-download" $ do
    it "FH-API-006.r2 preserves opaque bytes and recognizes only a complete error envelope" $ do
      doc <- checked (documentId "synthetic/+doc")
      let operation = downloadFiling doc
          octets = Bytes.pack [0,255,1]
      documentId "" `shouldSatisfy` isLeft
      requestQuery (describeRequest operation) `shouldBe` [("documentId", "synthetic/+doc")]
      statusCases operation
      interpretResponse operation 200 octets `shouldBe` Right (Observed octets)
      interpretResponse operation 200 "{\"x\":3}" `shouldBe` Right (Observed "{\"x\":3}")
      let extra = "{\"error\":\"metadata\",\"page\":1}"
      interpretResponse operation 200 extra `shouldBe` Right (Observed extra)
      interpretResponse operation 200 "{\"error\":\"invalid synthetic document\"}" `shouldSatisfy` isProviderFailure
      interpretResponse operation 200 "{\"error\":{\"code\":2}}" `shouldSatisfy` isProviderFailure
      interpretResponse operation 200 " { \"error\" : { \"message\":\"Unavailable\",\"code\":\"M\" } }\n"
        `shouldSatisfy` isProviderFailure
      forM_
        [ Bytes.pack [239,187,191] <> "{\"error\":\"visible after BOM\"}"
        , "{\"error\":\"first\",\"error\":\"second\"}"
        , "{\"error\":\"first\",\"\\u0065rror\":\"second\"}"
        , "{\"error\":{\"code\":1,\"c\\u006fde\":2}}"
        , "{\"error\":{\"code\":1,\"message\":false}}"
        , "{\"error\":{\"code\":\"X\",\"other\":1}}"
        , "{\"error\":{\"message\":\"no code\"}}"
        , "{\"error\":\" \"}"
        , "{\"error\":null}"
        , "{\"error\":\"unterminated}"
        , "{\"error\":\"complete\"}\NUL"
        ] $ \bytes -> interpretResponse operation 200 bytes `shouldBe` Right (Observed bytes)
      forM_ [202, 204, 206, 302] $ \status ->
        interpretResponse operation status "{\"error\":\"complete\"}"
          `shouldBe` Left (UnexpectedStatus status)
    it "preserves arbitrary payloads that cannot be JSON envelopes" $ property opaqueBytes
  describe "additional REST operations" $ do
    it "FH-API-009.r1 checks query rules and retains an explicit blank symbol for latest insider transactions" $ do
      latest <- checked (restOperation InsiderTransactions [("symbol", QueryText "")])
      requestQuery (describeRequest latest) `shouldBe` [("symbol", "")]
      (() <$ restOperation InsiderTransactions []) `shouldBe` Left (InvalidInput "symbol")
      let explicitRange = [("from", QueryDate (fromGregorian 2026 1 4)), ("international", QueryBoolean False)]
      optional <- checked (restOperation EarningsCalendar explicitRange)
      requestQuery (describeRequest optional) `shouldBe` [("from", "2026-01-04"), ("international", "false")]
      (() <$ restOperation MarketNews [("category", QueryText "unknown")])
        `shouldBe` Left (InvalidInput "category")
      (() <$ restOperation MarketNews [("category", QueryText "general"), ("category", QueryText "forex")])
        `shouldBe` Left (DuplicateInput "category")
    it "FH-API-010.r1 retains typed metadata and distinguishes missing from explicitly empty results" $ do
      operation <- checked (restOperation FinancialsReported [])
      let metadata = "{\"symbol\":\"SYNTH\",\"data\":null}"
      case interpretResponse operation 200 metadata of
        Right (InconclusiveWith result) ->
          restPayloadJSON result `shouldBe` object ["symbol" .= ("SYNTH" :: Text), "data" .= (Nothing :: Maybe Text)]
        other -> expectationFailure (show other)
      case interpretResponse operation 200 "{\"data\":[]}" of
        Right (ExplicitNoData result) -> restPayloadJSON result `shouldBe` object ["data" .= ([] :: [Text])]
        other -> expectationFailure (show other)
      interpretResponse operation 200 "{\"data\":false}" `shouldSatisfy` isShapeFailure
      sparseAndErrorCases operation
    forM_
      [ (InstitutionalOwnership, [("symbol", QueryText "SYNTH"), ("cusip", QueryText "000000001")])
      , (InstitutionalPortfolio, [("cik", QueryText "000000002")])
      ] $ \(endpoint, instrument) ->
        it ("preserves ISO dates across leap day for " ++ show endpoint) $ do
          let leapDay = fromGregorian 2024 2 29
              followingDay = fromGregorian 2024 3 1
              inputs fromDay toDay = instrument ++ [("from", QueryDate fromDay), ("to", QueryDate toDay)]
          operation <- checked (restOperation endpoint (inputs leapDay followingDay))
          drop (length instrument) (requestQuery (describeRequest operation))
            `shouldBe` [("from", "2024-02-29"), ("to", "2024-03-01")]
          (() <$ restOperation endpoint (inputs followingDay leapDay)) `shouldBe` Left ReversedDates
  describe "public inventory" $ do
    it "preserves independent access and evidence columns" $ do
      map (\c -> (operationId c, method c, pathSegments c, access c, responseKind c)) (take 4 supportedContracts)
        `shouldBe`
        [ ("company-profile2", GET, ["stock","profile2"], FreeWithinLimits, JSON)
        , ("quote", GET, ["quote"], AccessUnconfirmed, JSON)
        , ("global-filings-search", POST, ["global-filings","search"], Paid, JSON)
        , ("global-filings-download", GET, ["global-filings","download"], Paid, Opaque)
        ]
      take (length restEndpoints) (drop 4 supportedContracts) `shouldBe` map restContract restEndpoints
      length supportedContracts `shouldBe` 117
      length (filter ((== GET) . method) supportedContracts) `shouldBe` 114
      length (filter ((== Opaque) . responseKind) supportedContracts) `shouldBe` 1
      map liveEvidence supportedContracts `shouldBe` map (const "Unverified") supportedContracts
  describe "restricted and outside-menu operations" $ do
    it "FH-API-011.r1 preserves ordered messages and false, omits absent streaming, and validates in-filing JSON" $ do
      let messages = [ChatMessage "system" "Synthetic setup", ChatMessage "user" "Synthetic & query"]
          messageValues = [object ["role" .= chatRole m, "content" .= chatContent m] | m <- messages]
      chat <- checked (aiChat messages (Just False))
      omitted <- checked (aiChat messages Nothing)
      requestBody (describeRequest chat) `shouldBe` Just (object ["messages" .= messageValues, "stream" .= False])
      requestBody (describeRequest omitted) `shouldBe` Just (object ["messages" .= messageValues])
      (() <$ aiChat messages (Just True)) `shouldBe` Left (InvalidInput "stream")
      (() <$ aiChat [] Nothing) `shouldBe` Left (BlankInput "messages")
      filing <- checked (searchInFiling "synthetic & debt" "synthetic/+document")
      requestBody (describeRequest filing) `shouldBe`
        Just (object ["query" .= ("synthetic & debt" :: Text), "filingId" .= ("synthetic/+document" :: Text)])
      (() <$ searchInFiling "synthetic" "") `shouldBe` Left (BlankInput "filingId")
    it "retains both published company-profile employeeTotal types" $ do
      operation <- checked (restOperation LegacyCompanyProfile [("symbol", QueryText "SYNTH")])
      let payload employeeCount = object ["employeeTotal" .= employeeCount]
      forM_ [String "007", Number 7] $ \value ->
        observedPayload operation (payload value)
      forM_ [Bool True, object ["count" .= (7 :: Int)], toArray [Number 7]] $ \value ->
        responseFor operation (payload value) `shouldSatisfy` isShapeFailure
    describe "ordinary AI Chat response fields" $ do
      forM_ ["relatedQueries", "widgets"] $ \field ->
        it ("retains string and object entries in " ++ show field ++ " in order") $ do
          operation <- checked (aiChat [ChatMessage "user" "Synthetic input"] Nothing)
          let entry = object ["position" .= (2 :: Int)]
              text = String "Synthetic entry"
              payload = chatPayload field
          forM_ [[], [text], [entry], [entry, text]] $ \items ->
            observedPayload operation (payload (toArray items))
          forM_ [text, toArray [Number 7], toArray [Bool True], toArray [Null], toArray [toArray [text]]] $ \value ->
            responseFor operation (payload value) `shouldSatisfy` isShapeFailure
      forM_ ["chatId", "content", "querySummary"] $ \field ->
        it ("requires text in " ++ show field) $ do
          operation <- checked (aiChat [ChatMessage "user" "Synthetic input"] Nothing)
          observedPayload operation (chatPayload field (String "Synthetic text"))
          forM_ [Number 7, toArray [String "Synthetic text"]] $ \value ->
            responseFor operation (chatPayload field value) `shouldSatisfy` isShapeFailure
      forM_ ["tickers", "sources"] $ \field ->
        it ("requires object entries in " ++ show field) $ do
          operation <- checked (aiChat [ChatMessage "user" "Synthetic input"] Nothing)
          observedPayload operation (chatPayload field (toArray [object ["position" .= (2 :: Int)]]))
          responseFor operation (chatPayload field (toArray [String "Synthetic entry"])) `shouldSatisfy` isShapeFailure
    it "FH-API-012.r1 projects indicator options to a bodyless request and rejects collisions" $ do
      let inputs = [("symbol", QueryText "SYNTH"), ("resolution", QueryText "5"),
                    ("from", QueryInteger 1712345600), ("to", QueryInteger 1712345700),
                    ("indicator", QueryText "sma")]
      operation <- checked (technicalIndicatorWithOptions inputs [("period", "4")])
      requestBody (describeRequest operation) `shouldBe` Nothing
      filter ((== "period") . fst) (requestQuery (describeRequest operation)) `shouldBe` [("period", "4")]
      (() <$ technicalIndicatorWithOptions inputs [("symbol", "OTHER")]) `shouldBe` Left (DuplicateInput "symbol")
      (() <$ technicalIndicatorWithOptions inputs [("period", "3"), ("period", "4")])
        `shouldBe` Left (DuplicateInput "period")
    it "FH-API-013.r1 distinguishes no_data from contradictory candle values" $ do
      let inputs = [("symbol", QueryText "SYNTH"), ("resolution", QueryText "5"),
                    ("from", QueryInteger 1712345600), ("to", QueryInteger 1712345700)]
      operation <- checked (restOperation StockCandles inputs)
      case interpretResponse operation 200 "{\"s\":\"no_data\"}" of
        Right (ExplicitNoData result) -> restPayloadJSON result `shouldBe` object ["s" .= ("no_data" :: Text)]
        other -> expectationFailure (show other)
      interpretResponse operation 200 "{\"s\":\"no_data\",\"c\":[0]}" `shouldSatisfy` isShapeFailure
    forM_ [StockCandles, ForexCandles, CryptoCandles] $ \endpoint -> do
      let inputs = [("symbol", QueryText "SYNTH"), ("resolution", QueryText "5"),
                    ("from", QueryInteger 0), ("to", QueryInteger 600)]
      describe (show endpoint) $ before (checked (restOperation endpoint inputs)) $ do
        it "retains partial columns without reporting a price observation" $ \operation -> do
          forM_ [ object ["t" .= [0, 300 :: Int]]
                , object ["c" .= [0 :: Int]]
                , object ["t" .= [0 :: Int], "v" .= [7 :: Int], "c" .= Null]
                ] $ \partial ->
            case responseFor operation partial of
              Right (InconclusiveWith result) -> restPayloadJSON result `shouldBe` partial
              other -> expectationFailure (show other)
        it "rejects mismatched prices, timestamps and auxiliary columns" $ \operation -> do
          let decode = interpretResponse operation 200
          decode "{\"s\":\"ok\",\"t\":[0,300],\"c\":[3]}" `shouldSatisfy` isShapeFailure
          decode "{\"c\":[1],\"t\":[0],\"v\":[]}" `shouldSatisfy` isShapeFailure
          decode "{\"o\":[1],\"h\":[1,2]}" `shouldSatisfy` isShapeFailure
        it "keeps zero prices, optional volume and unknown fields" $ \operation ->
          forM_ ["o", "h", "l", "c"] $ \price ->
            observedPayload operation (object [price .= [0, 1 :: Int], "t" .= [0, 300 :: Int],
                                               "future" .= [True]])
        it "distinguishes empty columns, contradictory no_data and provider errors" $ \operation -> do
          forM_ [object ["s" .= String "no_data"], object ["c" .= ([] :: [Int]), "t" .= ([] :: [Int])]] $ \empty ->
            case responseFor operation empty of
              Right (ExplicitNoData result) -> restPayloadJSON result `shouldBe` empty
              other -> expectationFailure (show other)
          let decode = interpretResponse operation 200
          decode "{\"s\":\"no_data\",\"t\":[0]}" `shouldSatisfy` isShapeFailure
          decode "{\"error\":\"synthetic\",\"c\":[1],\"t\":[]}" `shouldSatisfy` isProviderFailure
    it "FH-API-014.r1 rejects misaligned prices and times and retains valid counted pages" $ do
      let inputs = [("symbol", QueryText "SYNTH"), ("date", QueryDate (fromGregorian 2026 2 13)),
                    ("limit", QueryInteger 10), ("skip", QueryInteger 0)]
      operation <- checked (restOperation StockTick inputs)
      interpretResponse operation 200 "{\"count\":1,\"p\":[0],\"t\":[]}" `shouldSatisfy` isShapeFailure
      interpretResponse operation 200 "{\"count\":0,\"p\":[0],\"t\":[1712345600000]}" `shouldSatisfy` isShapeFailure
      case interpretResponse operation 200 "{\"count\":1,\"p\":[0],\"t\":[1712345600000]}" of
        Right (Observed result) ->
          restPayloadJSON result `shouldBe` object ["count" .= (1 :: Int), "p" .= [0 :: Int], "t" .= [1712345600000 :: Integer]]
        other -> expectationFailure (show other)
    forM_
      [ (StockTick, [("symbol", QueryText "SYNTH")])
      , (StockNbbo, [("symbol", QueryText "SYNTH")])
      , (BondTick, [("isin", QueryText "US0000000001"), ("exchange", QueryText "trace")])
      ] $ \(endpoint, instrument) ->
        it ("enforces the inclusive tick page boundaries for " ++ show endpoint) $ do
          let inputs limit = instrument ++
                [("date", QueryDate (fromGregorian 2026 2 13)), ("limit", QueryInteger limit), ("skip", QueryInteger 0)]
          forM_ [(1, "1"), (25000, "25000")] $ \(limit, expected) -> do
            operation <- checked (restOperation endpoint (inputs limit))
            lookup "limit" (requestQuery (describeRequest operation)) `shouldBe` Just expected
          forM_ [0, 25001] $ \limit ->
            (() <$ restOperation endpoint (inputs limit)) `shouldBe` Left (InvalidInput "limit")
    it "keeps approval and outside-menu states separate from offline support" $ do
      let details endpoint = (access (restContract endpoint), lifecycle (restContract endpoint))
      details InternationalFilings `shouldBe` (ApprovalRequired, Listed)
      details AirlinePriceIndex `shouldBe` (AccessUnconfirmed, OutsideMenu)
      details Covid19 `shouldBe` (AccessUnconfirmed, OutsideMenu)

checked :: Show e => Either e a -> IO a
checked = either (fail . show) pure

toArray :: [Value] -> Value
toArray = toJSON

chatPayload :: Key -> Value -> Value
chatPayload "content" value = object ["content" .= value]
chatPayload field value = object ["content" .= String "Synthetic response", field .= value]

responseFor :: Operation RestPayload -> Value -> Either ResponseError (Response RestPayload)
responseFor operation = interpretResponse operation 200 . LazyBytes.toStrict . encode

observedPayload :: Operation RestPayload -> Value -> Expectation
observedPayload operation expected =
  case responseFor operation expected of
    Right (Observed result) -> restPayloadJSON result `shouldBe` expected
    other -> expectationFailure (show other)

statusCases :: (Show a, Eq a) => Operation a -> IO ()
statusCases operation =
  forM_ [(401, AuthenticationFailed), (403, AccessDenied), (429, RateLimited), (503, ServiceFailure 503)] $
    \(status, expected) -> interpretResponse operation status "{" `shouldBe` Left expected

sparseAndErrorCases :: (Show a, Eq a) => Operation a -> IO ()
sparseAndErrorCases operation = do
  interpretResponse operation 200 "{}" `shouldBe` Right Inconclusive
  interpretResponse operation 200 "{\"syntheticUnknown\":true}" `shouldBe` Right Inconclusive
  interpretResponse operation 200 "{\"error\":\"synthetic\"}" `shouldSatisfy` isProviderFailure
  interpretResponse operation 200 "{\"error\":{\"code\":7}}" `shouldSatisfy` isProviderFailure

isProviderFailure :: Either ResponseError a -> Bool
isProviderFailure (Left (ProviderFailure _)) = True
isProviderFailure _ = False

isMalformed :: Either ResponseError a -> Bool
isMalformed (Left (MalformedJson _)) = True
isMalformed _ = False

isShapeFailure :: Either ResponseError a -> Bool
isShapeFailure (Left (ResponseShapeMismatch _)) = True
isShapeFailure _ = False

opaqueBytes :: [Int] -> Property
opaqueBytes payload =
  length payload <= 1024 ==> case documentId "synthetic" of
    Left err -> error (show err)
    Right doc ->
      let bytes = Bytes.pack (0 : map fromIntegral payload)
      in interpretResponse (downloadFiling doc) 200 bytes === Right (Observed bytes)
