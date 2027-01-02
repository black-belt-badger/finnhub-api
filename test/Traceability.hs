{-# LANGUAGE OverloadedStrings #-}

module Traceability (traceabilitySpec) where

import Control.Monad (forM_, unless)
import qualified Data.ByteString as Bytes
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import Distribution.ModuleName (toFilePath)
import Distribution.PackageDescription
  ( PackageDescription, TestSuiteInterface (TestSuiteExeV10), benchmarks, exeName
  , executables, exposedModules, foreignLibs, library, modulePath, subLibraries
  , testInterface, testName, testSuites
  )
import Distribution.PackageDescription.Configuration (flattenPackageDescription)
import Distribution.PackageDescription.Parsec (parseGenericPackageDescriptionMaybe)
import Distribution.Pretty (prettyShow)
import Finnhub (RestEndpoint (TechnicalIndicator), operationId, restContract, restEndpoints, supportedContracts)
import PublicExports (publicExports)
import Test.Hspec (Spec, describe, it, shouldBe)
import Test.Hspec.Core.Spec (Tree (..), itemRequirement, runSpecM)

data Requirement = Requirement
  { requirementId :: T.Text
  , owner :: T.Text
  , exports :: [T.Text]
  , witness :: T.Text
  , context :: T.Text
  } deriving (Eq, Show)

data Entry = Entry
  { kind :: T.Text
  , identifier :: T.Text
  , entryOwner :: T.Text
  , entryContext :: T.Text
  , coverage :: T.Text
  } deriving (Eq, Ord, Show)

type Check = Either T.Text

traceabilitySpec :: Spec -> Spec
traceabilitySpec contracts = describe "Finnhub traceability" $ do
  it "reconciles README, EARS, public bindings, Cabal and the executable test inventory" $ do
    (checkInputs, requirements, manifest, registered) <- inputs contracts
    checkInputs requirements manifest registered `shouldBe` Right ()
  forM_ controls $ \(field, change) ->
    it ("rejects an isolated " ++ T.unpack field ++ " mutation") $ do
      (checkInputs, requirements, manifest, registered) <- inputs contracts
      checkInputs requirements manifest registered `shouldBe` Right ()
      let (changedRequirements, changedManifest, changedTests) = change requirements manifest registered
      checkInputs changedRequirements changedManifest changedTests `shouldBe` Left field

type Validate = T.Text -> T.Text -> [T.Text] -> Check ()

inputs :: Spec -> IO (Validate, T.Text, T.Text, [T.Text])
inputs contracts = do
  readme <- T.readFile "README.md"
  requirements <- T.readFile "docs/requirements.md"
  manifest <- T.readFile "docs/traceability.tsv"
  cabalFile <- Bytes.readFile "finnhub-api.cabal"
  package <- maybe (fail "Invalid finnhub-api.cabal") (pure . flattenPackageDescription)
    (parseGenericPackageDescriptionMaybe cabalFile)
  (_, inventory) <- runSpecM contracts
  let registered = filter (T.isPrefixOf "FH-API-") (concatMap testIds inventory)
  pure (validate readme package, requirements, manifest, registered)
  where
    testIds (Node _ children) = concatMap testIds children
    testIds (NodeWithCleanup _ _ children) = concatMap testIds children
    testIds (Leaf item) = take 1 (T.words (T.pack (itemRequirement item)))

controls :: [(T.Text, T.Text -> T.Text -> [T.Text] -> (T.Text, T.Text, [T.Text]))]
controls =
  [ prose "requirement owner" "| FH-API-001.r1 | API |" "| FH-API-001.r1 | Example |"
  , prose "requirement export" "`symbol`, `stockQuote`" "`nonexistentQuoteInput`, `stockQuote`"
  , prose "requirement revision" "| FH-API-001.r1 |" "| FH-API-001.r0 |"
  , prose "requirement context" "| `quote-input` |" "| `filing-search` |"
  , prose "execution witness" "| `FH-API-001.r1` |" "| `missing-witness` |"
  , ("export context", \r m t ->
      (r, T.replace "export\tquote\tAPI\tquote-observation\t" "export\tquote\tAPI\tfiling-search\t" m, t))
  , ("execution witness", \r m t -> (r, m, filter (/= "FH-API-001.r1") t))
  ]
  where
    prose field original mutant = (field, \r m t -> (T.replace original mutant r, m, t))

validate :: T.Text -> PackageDescription -> Validate
validate readme package reqText manifestText registered = do
  let hasSourceLink label path =
        ("[" <> label <> "](https://github.com/black-belt-badger/finnhub-api/blob/main/" <> path <> ")")
          `T.isInfixOf` readme
  check "README requirements link" (hasSourceLink "requirements" "docs/requirements.md")
  check "README example link" (hasSourceLink "examples/Main.hs" "examples/Main.hs")
  check "README public module" ("\nimport Finnhub\n" `T.isInfixOf` readme)
  requirements <- readRequirements reqText
  entries <- readManifest manifestText
  let select category = filter ((== category) . kind) entries
      requirementRows = select "requirement"
      operationRows = select "operation"
      componentRows = select "component"
      exportRows = select "export"
      declaredBindings = map T.pack (concatMap snd publicExports)
  check "requirement revision" (same (map requirementId requirements) (map identifier requirementRows)
    && same (map requirementId requirements) (map requirementId expectedRequirements))
  forM_ expectedRequirements $ \expected -> do
    actual <- unique "requirement revision" requirementId (requirementId expected) requirements
    row <- unique "requirement revision" identifier (requirementId expected) requirementRows
    check "requirement owner" (owner actual == owner expected && entryOwner row == owner expected)
    check "requirement export" (same (exports actual) (exports expected)
      && all (`elem` declaredBindings) (exports actual))
    check "requirement context" (context actual == context expected && entryContext row == context expected)
    check "execution witness" (witness actual == witness expected && coverage row == "contracts")
  check "execution witness" (same registered (map witness requirements))
  check "operation surface" (same (map operationId supportedContracts) (map identifier operationRows))
  check "operation metadata" (same operations operationRows && all ((`elem` declaredBindings) . coverage) operationRows)
  check "component inventory" (same (componentNames package) (map identifier componentRows))
  check "Cabal component entry points" (hasEntryPoints package)
  check "component metadata" (same components componentRows)
  check "export coverage" (same declaredBindings (concatMap (T.words . coverage) exportRows))
  check "export groups" (same [name | (name, _, _) <- exportGroups] (map identifier exportRows))
  check "export group roots" (same (map fst publicExports) (concat [roots | (_, _, roots) <- exportGroups]))
  forM_ exportGroups $ \(name, expectedContext, roots) -> do
    row <- unique "export groups" identifier name exportRows
    check "export owner" (entryOwner row == "API")
    check "export context" (entryContext row == expectedContext)
    let bindings = [T.pack member | (root, members) <- publicExports, root `elem` roots, member <- members]
    check "export group bindings" (same bindings (T.words (coverage row)))
  where
    same :: Ord a => [a] -> [a] -> Bool
    same a b = sort a == sort b

componentNames :: PackageDescription -> [T.Text]
componentNames package =
  [ "library" | Just _ <- [library package] ] ++
  [ "transport" | [_] <- [subLibraries package] ] ++
  map (T.pack . prettyShow . testName) (testSuites package) ++
  map (T.pack . prettyShow . exeName) (executables package)

hasEntryPoints :: PackageDescription -> Bool
hasEntryPoints package =
  null (foreignLibs package) && null (benchmarks package)
    && case (library package, subLibraries package, testSuites package, executables package) of
      (Just lib, [client], [suite], executables') ->
        sort (map toFilePath (exposedModules lib)) == ["Finnhub", "Finnhub/AlternativeData", "Finnhub/Analyst", "Finnhub/CompanyData", "Finnhub/Discovery", "Finnhub/EnterpriseData", "Finnhub/Events", "Finnhub/Filings", "Finnhub/FundData", "Finnhub/Fundamentals", "Finnhub/Funds", "Finnhub/MarketData", "Finnhub/Prices", "Finnhub/ReferenceLists", "Finnhub/Statements", "Finnhub/Stream", "Finnhub/Typed"]
          && sort (map toFilePath (exposedModules client)) == ["Finnhub/Account/Rehearsal", "Finnhub/Account/Verification", "Finnhub/Client", "Finnhub/Stream/Session"]
          && case testInterface suite of
            TestSuiteExeV10 _ file -> file == "Spec.hs"
              && sort (map modulePath executables') == ["AccountRehearsal.hs", "AccountVerification.hs", "AdditionalResults.hs", "HttpQuote.hs", "Main.hs", "StreamSession.hs"]
            _ -> False
      _ -> False

readRequirements :: T.Text -> Check [Requirement]
readRequirements contents = do
  check "EARS table header" (header `elem` T.lines contents)
  let rows = drop 2 (dropWhile (/= header) (T.lines contents))
  traverse parseRow (takeWhile ("|" `T.isPrefixOf`) rows)
  where
    header = "| Requirement | Owner | EARS requirement | Export | Witness | Context | Limit |"
    parseRow line = case map T.strip (T.splitOn "|" line) of
      ["", name, requirementOwner, ears, bindings, test, scope, limit, ""] -> do
        check "EARS statement" (not (T.null ears) && "SHALL" `T.isInfixOf` ears)
        check "EARS limit" (not (T.null limit))
        Requirement name requirementOwner
          <$> traverse code (T.splitOn "," bindings)
          <*> code test <*> code scope
      _ -> Left "EARS table row"
    code field = case T.stripPrefix "`" (T.strip field) >>= T.stripSuffix "`" of
      Just value | not (T.null value) -> Right value
      _ -> Left "EARS inline code"

readManifest :: T.Text -> Check [Entry]
readManifest contents = case T.lines contents of
  "kind\tidentifier\towner\tcontext\twitness-or-coverage" : rows -> traverse parseRow rows
  _ -> Left "manifest header"
  where
    parseRow line = case T.splitOn "\t" line of
      [k, i, o, c, w] | k `elem` ["requirement", "operation", "component", "export"] -> Right (Entry k i o c w)
      _ -> Left "manifest row"

unique :: T.Text -> (a -> T.Text) -> T.Text -> [a] -> Check a
unique field key name rows = case filter ((== name) . key) rows of
  [row] -> Right row
  _ -> Left field

check :: T.Text -> Bool -> Check ()
check field ok = unless ok (Left field)

-- These bindings are the contract of each executable requirement witness.
expectedRequirements :: [Requirement]
expectedRequirements =
  [ api "FH-API-001.r1" ["symbol", "stockQuote"] "quote-input"
  , api "FH-API-002.r1" ["interpretResponse"] "http-status"
  , api "FH-API-003.r1" ["quoteChange"] "quote-fields"
  , api "FH-API-004.r1" ["interpretResponse"] "json-error"
  , api "FH-API-005.r1" ["stockQuote", "interpretResponse"] "quote-observation"
  , api "FH-API-006.r2" ["downloadFiling", "interpretResponse"] "complete-download"
  , api "FH-API-007.r1" ["searchFilings", "filingSymbols"] "filing-symbols"
  , api "FH-API-008.r1" ["searchFilings", "SearchResults", "Response"] "filing-metadata"
  , api "FH-API-009.r1" ["restOperation", "restQueryParameters"] "rest-query"
  , api "FH-API-010.r1" ["restOperation", "restPayloadJSON"] "rest-result"
  , api "FH-API-011.r1" ["aiChat", "searchInFiling"] "rest-body"
  , api "FH-API-012.r1" ["technicalIndicatorWithOptions"] "indicator-query"
  , api "FH-API-013.r1" ["restOperation", "interpretResponse"] "candle-status"
  , api "FH-API-014.r1" ["restOperation", "restPayloadJSON"] "aligned-page"
  ]
  where
    api name bindings scope = Requirement name "API" bindings name scope

operations :: [Entry]
operations =
  [ api "company-profile2" "profile-input" "companyProfile"
  , api "quote" "quote-input" "stockQuote"
  , api "global-filings-search" "filing-search" "searchFilings"
  , api "global-filings-download" "complete-download" "downloadFiling"
  , api "ai-chat" "rest-body" "aiChat"
  , api "search-in-filing" "rest-body" "searchInFiling"
  ] ++ [
    if endpoint == TechnicalIndicator
      then api (operationId (restContract endpoint)) "indicator-query" "technicalIndicatorWithOptions"
      else api (operationId (restContract endpoint)) "rest-query" "restOperation"
    | endpoint <- restEndpoints
  ]
  where
    api name = Entry "operation" name "API"

components :: [Entry]
components =
  [ Entry "component" "library" "API" "public-api" "Finnhub"
  , Entry "component" "transport" "API" "http-transport" "Finnhub.Client"
  , Entry "component" "finnhub-account-rehearsal" "Example" "account-rehearsal" "Main"
  , Entry "component" "finnhub-account-verification" "Example" "account-verification" "Main"
  , Entry "component" "finnhub-http-example" "Example" "loopback-example" "Main"
  , Entry "component" "finnhub-stream-example" "Example" "loopback-stream" "Main"
  , Entry "component" "contracts" "API" "offline-witnesses" "Main"
  , Entry "component" "finnhub-offline-example" "Example" "installed-example" "Main"
  , Entry "component" "finnhub-typed-results-example" "Example" "installed-example" "Main"
  ]

-- Each group lists top-level bindings. Constructors and field selectors
-- come from the compiler inventory so a record change has one source.
exportGroups :: [(T.Text, T.Text, [String])]
exportGroups =
  [ ("public-request", "public-api",
      [ "restPrefix", "Operation", "Request", "requestContract", "requestQuery", "requestBody"
      , "describeRequest", "interpretResponse", "Contract", "Method", "ResponseKind", "Access"
      , "Lifecycle", "supportedContracts"
      ])
  , ("public-result", "public-api", ["Response", "ResponseError", "ValidationError"])
  , ("identifiers", "profile-input", ["Symbol", "symbol", "Isin", "isin", "Cusip", "cusip", "CompanyIdentifier"])
  , ("profile", "profile-input", ["CompanyProfile", "companyProfile"])
  , ("quote", "quote-observation", ["Quote", "stockQuote"])
  , ("filing-search", "filing-search",
      [ "FilingFilter", "FilingOptions", "defaultFilingOptions", "FilingSearch", "filingSearch"
      , "FilingMatch", "SearchResults", "searchFilings"
      ])
  , ("filing-download", "complete-download", ["DocumentId", "documentId", "downloadFiling"])
  , ("additional-rest", "rest-query",
      [ "RestEndpoint", "restEndpoints", "restContract", "restQueryParameters", "QueryParameter"
      , "restQueryRules", "QueryKind", "QueryRule", "QueryValue", "restOperation"
      , "technicalIndicatorWithOptions", "RestPayload", "restPayloadJSON"
      ])
  , ("additional-post", "rest-body", ["ChatMessage", "aiChat", "searchInFiling"])
  ]
