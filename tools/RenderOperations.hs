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
  , "Each path is relative to the Finnhub `/api/v1` prefix. Request values are raw"
  , "text. See [the offline requirements](../docs/requirements.md) for response"
  , "classification and the [offline example](../examples/Main.hs) for usage."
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
  where code value = "`" <> value <> "`"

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
  "technical-indicator" -> Right ("technicalIndicatorWithOptions", "Required symbol, resolution, interval, and indicator with optional named query options")
  _ -> case find ((== identifier) . operationId . restContract) restEndpoints of
    Nothing -> Left ("Missing request documentation for " <> identifier)
    Just endpoint -> Right
      ("restOperation " <> Text.pack (show endpoint), queryDocumentation (restQueryParameters endpoint) (restQueryRules endpoint))

queryDocumentation :: [QueryParameter] -> [QueryRule] -> Text
queryDocumentation [] _ = "None"
queryDocumentation parameters rules = Text.intercalate ", " (map describe parameters)
  <> if null rules then "" else ". " <> Text.intercalate ". " (map rule rules)
  where
    describe parameter = "`" <> queryKey parameter <> "` (" <> presence parameter <> ")"
    presence parameter = case queryKind parameter of
      TextParameter True -> necessity parameter <> ", allows empty"
      IntegerRange lower upper -> necessity parameter <> ", " <> bound lower <> "–" <> bound upper <> " inclusive"
      _ -> necessity parameter
    bound = Text.pack . show
    necessity parameter
      | queryRequired parameter = "required"
      | otherwise = "optional"
    rule condition = case condition of
      AtLeastOne keys -> "At least one of " <> keysText keys
      ExactlyOne keys -> "Exactly one of " <> keysText keys
      AtMostOne keys -> "At most one of " <> keysText keys
      WhenChoice key value target choices ->
        "With `" <> key <> "=" <> value <> "`, `" <> target <> "` accepts " <> keysText choices
    keysText = Text.intercalate ", " . map (\key -> "`" <> key <> "`")
