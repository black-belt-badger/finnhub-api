{-# LANGUAGE OverloadedStrings #-}

-- | Discovery links published in the guide outside the Swagger inventory.
module Finnhub.ReferenceLists
  ( ReferenceList (..)
  , CsvReferenceList (..)
  , referenceList
  , referenceCsv
  , referenceContracts
  ) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8')
import Finnhub.Internal.Operation
import qualified Text.Parsec as P
import Text.Parsec.Text (Parser)

-- | These links do not declare a response schema.
data ReferenceList
  = InstitutionalIdentifiers | IndexIdentifiers | EtfIdentifiers
  | MutualFundIdentifiers | TranscriptSymbols | PresentationSymbols
  deriving (Bounded, Enum, Eq, Show)

-- | Explicit CSV links, including the only documented bond list mode.
data CsvReferenceList = EtfCsv | MutualFundCsv | BondCsv
  deriving (Bounded, Enum, Eq, Show)

referenceList :: ReferenceList -> Operation ByteString
referenceList source = opaqueOperation (listContract source) []

-- | Decode UTF-8 CSV without imposing a provider-specific header or column
-- schema. Preserve the order and string value of every field.
referenceCsv :: CsvReferenceList -> Operation [[Text]]
referenceCsv source = projectOperation decodeCsv $
  opaqueOperation (csvContract source) [("type", "csv")]
  where
    decodeCsv bytes = do
      text <- either (const (fail "Invalid UTF-8 CSV")) pure (decodeUtf8' bytes)
      either (const (fail "Malformed CSV")) pure (P.parse csv "reference list" text)

csv :: Parser [[Text]]
csv = (P.eof *> pure []) P.<|> do
  first <- row
  rest <- P.many (P.try (lineEnding *> P.lookAhead P.anyChar) *> row)
  _ <- P.optional lineEnding
  P.eof
  pure (first : rest)
  where
    row = map T.pack <$> P.sepBy1 field (P.char ',')
    field = quoted P.<|> P.many (P.noneOf ",\"\r\n")
    quoted = P.char '"' *> P.many (P.try (P.string "\"\"" *> pure '"') P.<|> P.noneOf "\"") <* P.char '"'
    lineEnding = P.try (P.string "\r\n") P.<|> P.string "\n"

referenceContracts :: [Contract]
referenceContracts = map listContract [minBound .. maxBound] ++ [csvContract BondCsv]

listContract :: ReferenceList -> Contract
listContract source = case source of
  InstitutionalIdentifiers -> entry "institutional-list" ["institutional", "list"] "institutional-portfolio-13f"
  IndexIdentifiers -> entry "index-list" ["index", "list"] "indices-constituents"
  EtfIdentifiers -> entry "etf-list" ["etf", "list"] "etfs-profile"
  MutualFundIdentifiers -> entry "mutual-fund-list" ["mutual-fund", "list"] "mutual-fund-profile"
  TranscriptSymbols -> entry "transcript-symbol-list" ["stock", "transcripts", "symbol"] "transcripts-list"
  PresentationSymbols -> entry "presentation-symbol-list" ["stock", "presentation", "symbol"] "stock-presentation-slide-api"

csvContract :: CsvReferenceList -> Contract
csvContract source = case source of
  EtfCsv -> listContract EtfIdentifiers
  MutualFundCsv -> listContract MutualFundIdentifiers
  BondCsv -> entry "bond-list" ["bond", "list"] "bond-profile"

entry :: Text -> [Text] -> Text -> Contract
entry identifier path guide = Contract
  { operationId = identifier, method = GET, pathSegments = path
  , family = "Guide-linked reference lists", responseKind = Opaque
  , access = AccessUnconfirmed, lifecycle = OutsideMenu
  , accessSource = "https://finnhub.io/docs/api/" <> guide
  , accessAsOf = "2027-01-02", offlineEvidence = "Synthetic loopback fixture"
  , liveEvidence = "Unverified"
  }
