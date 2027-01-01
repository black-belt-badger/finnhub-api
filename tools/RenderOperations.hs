{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Monad (unless)
import Data.List (find)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.IO as Text
import Finnhub
import System.Environment (getArgs)

main :: IO ()
main = do
  arguments <- getArgs
  body <- either (fail . Text.unpack) pure (traverse row supportedContracts)
  let contents = Text.unlines (heading ++ body)
  case arguments of
    [file] -> Text.writeFile file contents
    ["--check", file] -> do
      existing <- Text.readFile file
      unless (existing == contents) (fail "Operation documentation differs from the public inventory")
    _ -> fail "Usage: render-operations [--check] FILE"

heading :: [Text]
heading =
  [ "# REST operations"
  , ""
  , "Each path is relative to `/api/v1`. See [the offline requirements](../docs/requirements.md)"
  , "for response classification and [the offline example](../examples/Main.hs) for usage."
  , ""
  , "## Building a query"
  , ""
  , "Pass `restOperation` an endpoint and a list of `(Text, QueryValue)` pairs."
  , "Use `[]` for operations with no parameters. Omit optional keys to leave them"
  , "out of the request. Unknown and duplicate keys fail validation."
  , ""
  , "```haskell"
  , "{-# LANGUAGE OverloadedStrings #-}"
  , "import Finnhub"
  , ""
  , "news = restOperation MarketNews [(\"category\", QueryText \"general\"), (\"minId\", QueryInteger 0)]"
  , "latest = restOperation InsiderTransactions [(\"symbol\", QueryText \"\")]"
  , "```"
  , ""
  , "The second query sends `symbol=` and omits `from` and `to`. Omitting `symbol` fails."
  , ""
  , "- `QueryText` takes raw `Text`. Use the exact spelling of listed choices."
  , "  Avoid surrounding whitespace and control characters. Empty text is valid only where indicated."
  , "- `QueryDate` takes a `Day` in years 1 through 9999 and renders it as `YYYY-MM-DD`."
  , "- `QueryInteger` takes an `Int64`. Integer `from` and `to` are Unix seconds."
  , "- `QueryBoolean` takes a `Bool`. An explicit `False` sends `false`."
  , ""
  , "## Regenerating this reference"
  , ""
  , "Run these commands from the repository root. Add `--check` before the output"
  , "path to compare the generated text with the file without writing it."
  , ""
  , "```sh"
  , "cabal build lib:finnhub-api"
  , "cabal exec -- runghc -package=finnhub-api tools/RenderOperations.hs derived/operations.md"
  , "```"
  , ""
  , "## Operation inventory"
  , ""
  , "| Operation | Method and path | Family | Builder | Request fields | Response | Access | Lifecycle | Offline evidence | Live evidence |"
  , "| --- | --- | --- | --- | --- | --- | --- | --- | --- | --- |"
  ]

row :: Contract -> Either Text Text
row contract = do
  (builder, fields) <- requestDocumentation (operationId contract)
  pure $ "| " <> Text.intercalate " | "
    [ operationId contract
    , code (Text.pack (show (method contract)) <> " /" <> Text.intercalate "/" (pathSegments contract))
    , family contract
    , code builder
    , fields
    , case responseKind contract of
        JSON -> "JSON"
        Opaque -> "Opaque bytes (HTTP 200)"
    , "[" <> accessLabel (access contract) <> "](" <> accessSource contract <> ") (" <> accessAsOf contract <> ")"
    , case lifecycle contract of
        Listed -> "Listed in provider menu"
        OutsideMenu -> "Outside provider menu"
    , offlineEvidence contract
    , liveEvidence contract
    ] <> " |"

code :: Text -> Text
code value = "`" <> value <> "`"

accessLabel :: Access -> Text
accessLabel FreeWithinLimits = "Free within limits"
accessLabel AccessUnconfirmed = "Access unconfirmed"
accessLabel Paid = "Paid"
accessLabel ApprovalRequired = "Approval required"

requestDocumentation :: Text -> Either Text (Text, Text)
requestDocumentation identifier = case identifier of
  "company-profile2" -> Right ("companyProfile", "One of `symbol`, `isin`, or `cusip` in the query")
  "quote" -> Right ("stockQuote", "`symbol` in the query")
  "global-filings-search" -> Right ("searchFilings", "Search query and optional filing filters in a JSON body")
  "global-filings-download" -> Right ("downloadFiling", "`documentId` in the query")
  "ai-chat" -> Right ("aiChat", "Ordered `messages` and optional explicit `stream: false` in a JSON body")
  "search-in-filing" -> Right ("searchInFiling", "`query` and `filingId` in a JSON body")
  _ -> case find ((== identifier) . operationId . restContract) restEndpoints of
    Nothing -> Left ("Missing request documentation for " <> identifier)
    Just endpoint ->
      let fields = queryDocumentation (restQueryParameters endpoint) (restQueryRules endpoint)
          builder = "restOperation " <> Text.pack (show endpoint)
      in case endpoint of
        TechnicalIndicator -> Right ("technicalIndicatorWithOptions", fields
          <> ". Pass extra options as nonblank `(Text, Text)` pairs. Each key must be unique and distinct from these fields."
          <> " Without options use " <> code builder <> ".")
        _ -> Right (builder, fields)

queryDocumentation :: [QueryParameter] -> [QueryRule] -> Text
queryDocumentation [] _ = "None"
queryDocumentation parameters rules = Text.intercalate ". "
  (Text.intercalate ", " (map describe parameters) : ordering ++ map rule rules)
  where
    parameterNames = map queryKey parameters
    ordering = ["When both are given, `from` ≤ `to`" | all (`elem` parameterNames) ["from", "to"]]
    describe parameter = code (queryKey parameter) <> " (" <> necessity parameter
      <> ", " <> valueType (queryKind parameter) <> ")"
    valueType kind = case kind of
      TextParameter False -> "`QueryText`"
      TextParameter True -> "`QueryText`, allows `\"\"`"
      ChoiceParameter choices -> "`QueryText`, one of " <> keysText choices
      DateParameter -> "`QueryDate`"
      IntegerParameter Nothing -> "`QueryInteger`"
      IntegerParameter (Just lower) -> "`QueryInteger` ≥ " <> bound lower
      IntegerRange lower upper -> "`QueryInteger`, " <> bound lower <> "–" <> bound upper <> " inclusive"
      BooleanParameter -> "`QueryBoolean`"
    bound = Text.pack . show
    necessity parameter
      | queryRequired parameter = "required"
      | otherwise = "optional"
    rule condition = case condition of
      AtLeastOne keys -> "At least one of " <> keysText keys
      ExactlyOne keys -> "Exactly one of " <> keysText keys
      AtMostOne keys -> "At most one of " <> keysText keys
      WhenChoice key value target choices ->
        "With " <> code (key <> "=" <> value) <> ", " <> code target
          <> " must be " <> Text.intercalate " or " (map code choices)
    keysText = Text.intercalate ", " . map code
