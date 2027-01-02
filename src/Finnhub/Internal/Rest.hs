{-# LANGUAGE OverloadedStrings #-}

module Finnhub.Internal.Rest
  ( RestEndpoint (..)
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
  , additionalPostContracts
  , RestPayload
  , restPayloadJSON
  ) where

import Control.Monad (unless, when)
import Data.Aeson (Value (..), object, (.=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as Fields
import Data.Aeson.Types (Parser)
import Data.Int (Int64)
import Data.Maybe (catMaybes)
import qualified Data.Scientific as Scientific
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Calendar (Day, addGregorianYearsClip)
import Finnhub.Internal.Operation
import Finnhub.Internal.RestCatalog

-- | A raw argument. The endpoint's parameter list specifies the accepted
-- type and distinguishes omission from a supplied empty string or false.
data QueryValue
  = QueryText Text
  | QueryDate Day
  | QueryInteger Int64
  | QueryBoolean Bool
  deriving (Eq, Show)

-- | A validated JSON payload. Dynamic and provider-added fields, numbers,
-- nulls, and array order remain available in the original JSON structure.
newtype RestPayload = RestPayload { restPayloadJSON :: Value }
  deriving (Eq, Show)

restEndpoints :: [RestEndpoint]
restEndpoints = [minBound .. maxBound]

restContract :: RestEndpoint -> Contract
restContract = endpointContract . definition

restQueryParameters :: RestEndpoint -> [QueryParameter]
restQueryParameters = endpointQuery . definition

-- | Conditions that apply to groups of query arguments.
restQueryRules :: RestEndpoint -> [QueryRule]
restQueryRules = endpointRules . definition

-- | Construct an offline operation from checked raw query arguments.
-- Unspecified optional parameters are absent on the wire.
restOperation :: RestEndpoint -> [(Text, QueryValue)] -> Either ValidationError (Operation RestPayload)
restOperation endpoint supplied = buildGet endpoint supplied []

-- | Append named indicator options to the raw query. A key may appear only
-- once and cannot replace a parameter belonging to the endpoint itself.
technicalIndicatorWithOptions
  :: [(Text, QueryValue)] -> [(Text, Text)] -> Either ValidationError (Operation RestPayload)
technicalIndicatorWithOptions = buildGet TechnicalIndicator

buildGet :: RestEndpoint -> [(Text, QueryValue)] -> [(Text, Text)] -> Either ValidationError (Operation RestPayload)
buildGet endpoint supplied extras = do
  rejectUnknownOrRepeated parameters supplied
  verifyRangeOrder supplied
  mapM_ (checkRule supplied) (endpointRules spec)
  query <- catMaybes <$> traverse (encodeParameter supplied) parameters
  verifyInstitutionalWindow endpoint supplied
  options <- encodeOptions (map queryKey parameters) extras
  let shape = case (endpoint, lookup "indicator" supplied, endpointResponse spec) of
        (TechnicalIndicator, Just (QueryText name), ResultStatus (ObjectShape fields) _) ->
          let selected = [name | name `notElem` map fst fields]
          in ResultStatus (ObjectShape (fields ++ [(key, ArrayShape NumberShape) | key <- selected])) selected
        _ -> endpointResponse spec
  pure (jsonOperation (endpointContract spec) (query ++ options) Nothing (interpretPayload shape))
  where
    spec = definition endpoint
    parameters = endpointQuery spec

encodeOptions :: [Text] -> [(Text, Text)] -> Either ValidationError [(Text, Text)]
encodeOptions _ [] = Right []
encodeOptions seen ((key, value) : rest)
  | key `elem` seen = Left (DuplicateInput key)
  | otherwise = do
      name <- checkedText "indicator option" key
      encoded <- checkedText key value
      ((name, encoded) :) <$> encodeOptions (key : seen) rest

rejectUnknownOrRepeated :: [QueryParameter] -> [(Text, QueryValue)] -> Either ValidationError ()
rejectUnknownOrRepeated parameters = walk []
  where
    walk _ [] = Right ()
    walk seen ((key, _) : rest)
      | key `elem` seen = Left (DuplicateInput key)
      | all ((/= key) . queryKey) parameters = Left (InvalidInput key)
      | otherwise = walk (key : seen) rest

verifyRangeOrder :: [(Text, QueryValue)] -> Either ValidationError ()
verifyRangeOrder supplied = case (lookup "from" supplied, lookup "to" supplied) of
  (Just (QueryDate first), Just (QueryDate lastDay)) | first > lastDay -> Left ReversedDates
  (Just (QueryInteger first), Just (QueryInteger lastSecond)) | first > lastSecond -> Left ReversedDates
  _ -> Right ()

verifyInstitutionalWindow :: RestEndpoint -> [(Text, QueryValue)] -> Either ValidationError ()
verifyInstitutionalWindow endpoint supplied =
  case (lookup "from" supplied, lookup "to" supplied) of
    (Just (QueryDate first), Just (QueryDate lastDay))
      | endpoint `elem` [InstitutionalOwnership, InstitutionalPortfolio]
      , lastDay > addGregorianYearsClip 1 first -> Left (InvalidInput "to")
    _ -> Right ()

checkRule :: [(Text, QueryValue)] -> QueryRule -> Either ValidationError ()
checkRule supplied rule = case rule of
  AtLeastOne keys -> require keys (not . null)
  ExactlyOne keys -> require keys ((== 1) . length)
  AtMostOne keys -> require keys ((<= 1) . length)
  WhenChoice key expected related allowed
    | lookup key supplied == Just (QueryText expected) ->
        unless (lookup related supplied `elem` map (Just . QueryText) allowed)
          (Left (InvalidInput related))
    | otherwise -> Right ()
  where
    require keys permits = unless (permits (filter (`elem` map fst supplied) keys))
      (Left (InvalidInput (Text.intercalate "/" keys)))

encodeParameter :: [(Text, QueryValue)] -> QueryParameter -> Either ValidationError (Maybe (Text, Text))
encodeParameter supplied parameter = case lookup key supplied of
  Nothing | queryRequired parameter -> Left (InvalidInput key)
          | otherwise -> Right Nothing
  Just suppliedValue -> Just . (,) key <$> encode suppliedValue
  where
    key = queryKey parameter
    encode value = case (queryKind parameter, value) of
      (TextParameter allowsEmpty, QueryText text)
        | allowsEmpty && Text.null text -> Right text
        | otherwise -> checkedText key text
      (ChoiceParameter choices, QueryText text)
        | text `elem` choices -> Right text
        | otherwise -> Left (InvalidInput key)
      (DateParameter, QueryDate date) -> wireDate key date
      (IntegerParameter minimumValue, QueryInteger number)
        | maybe True (number >=) minimumValue -> wireInteger number
      (IntegerRange lower upper, QueryInteger number)
        | lower <= number && number <= upper -> wireInteger number
      (BooleanParameter, QueryBoolean flag) -> Right (if flag then "true" else "false")
      _ -> Left (InvalidInput key)
    wireInteger = Right . Text.pack . show

data Presence = MissingEvidence | EmptyCollection | Evidence
  deriving (Eq, Show)

-- | A message in an offline, non-streaming AI Chat request.
data ChatMessage = ChatMessage
  { chatRole :: Text
  , chatContent :: Text
  } deriving (Eq, Show)

aiChat :: [ChatMessage] -> Maybe Bool -> Either ValidationError (Operation RestPayload)
aiChat messages stream = do
  when (null messages) (Left (BlankInput "messages"))
  when (stream == Just True) (Left (InvalidInput "stream"))
  encoded <- traverse encodeMessage messages
  let body = object (["messages" .= encoded] ++ maybe [] (\flag -> ["stream" .= flag]) stream)
  pure (postOperation aiChatDefinition body)
  where
    encodeMessage (ChatMessage role content) = do
      validRole <- checkedText "role" role
      validContent <- checkedText "content" content
      pure (object ["role" .= validRole, "content" .= validContent])

searchInFiling :: Text -> Text -> Either ValidationError (Operation RestPayload)
searchInFiling query filingId = do
  validQuery <- checkedText "query" query
  validId <- checkedText "filingId" filingId
  pure (postOperation inFilingDefinition (object ["query" .= validQuery, "filingId" .= validId]))

additionalPostContracts :: [Contract]
additionalPostContracts = map endpointContract [aiChatDefinition, inFilingDefinition]

postOperation :: EndpointDefinition -> Value -> Operation RestPayload
postOperation spec body =
  jsonOperation (endpointContract spec) [] (Just body) (interpretPayload (endpointResponse spec))

interpretPayload :: ResultShape -> Value -> Parser (Response RestPayload)
interpretPayload resultShape raw = do
  presence <- inspect shape raw
  let payload = RestPayload raw
  case (resultShape, raw) of
    (ResultFields _ evidenceKeys, Object fields) -> fromFields presence payload fields evidenceKeys
    (ResultAligned _ alignment, Object fields) -> alignedRows alignment presence fields
    (ResultStatus _ evidenceKeys, Object fields) -> do
      result <- fromFields presence payload fields evidenceKeys
      if Fields.lookup "s" fields == Just (String "no_data")
        then case result of
          Observed _ -> fail "The response supplies values with status no_data"
          _ -> pure (ExplicitNoData payload)
        else pure result
    _ -> pure $ case presence of
      Evidence -> Observed payload
      EmptyCollection -> ExplicitNoData payload
      MissingEvidence -> Inconclusive
  where
    shape = case resultShape of
      ResultValue valueShape -> valueShape
      ResultFields valueShape _ -> valueShape
      ResultStatus valueShape _ -> valueShape
      ResultAligned valueShape _ -> valueShape
    fromFields presence payload fields evidenceKeys = do
      evidence <- traverse (fieldPresence shape fields) evidenceKeys
      pure $ if Evidence `elem` evidence then Observed payload
        else if EmptyCollection `elem` evidence then ExplicitNoData payload
        else if presence == Evidence then InconclusiveWith payload
        else Inconclusive

alignedRows :: Alignment -> Presence -> Fields.KeyMap Value -> Parser (Response RestPayload)
alignedRows alignment presence fields = case alignment of
  CountedPage core auxiliary -> do
    let columns = map column core
        widths = catMaybes (columns ++ map column auxiliary)
    case sequence columns of
      Just (size : _) -> checkWidths size widths
        (case Fields.lookup "count" fields of
          Just (Number count) -> count == fromIntegral size
          _ -> True)
      _ | Fields.lookup "count" fields == Just (Number 0) -> checkWidths 0 widths True
        | otherwise -> fail "The page omits price or timestamp arrays"
  BondBarSeries -> case (Fields.lookup "s" fields, column "c", column "t") of
    (Just (String "ok"), Just prices, Just times) -> checkWidths prices [times] True
    (Just (String "no_data"), prices, times) -> checkWidths 0 (catMaybes [prices, times]) True
    _ -> fail "Invalid bond bar status or missing arrays"
  CandleSeries -> do
    let prices = catMaybes (map column ["o", "h", "l", "c"])
        times = column "t"
        widths = catMaybes [times, column "v"] ++ prices
    case widths of
      _ | Fields.lookup "s" fields == Just (String "no_data") -> checkWidths 0 widths True
      [] -> pure (if presence == Evidence then InconclusiveWith payload else Inconclusive)
      size : rest
        | any (/= size) rest -> fail "The candle column lengths disagree"
        | size == 0 -> pure (ExplicitNoData payload)
        | times == Nothing || null prices -> pure (InconclusiveWith payload)
        | otherwise -> pure (Observed payload)
  where
    payload = RestPayload (Object fields)
    column key = case Fields.lookup (Key.fromText key) fields of
      Just (Array values) -> Just (length values)
      _ -> Nothing
    checkWidths size sizes countAgrees
      | countAgrees && all (== size) sizes = pure (if size > 0 then Observed payload else ExplicitNoData payload)
      | otherwise = fail "The response count and parallel array lengths disagree"

fieldPresence :: Shape -> Fields.KeyMap Value -> Text -> Parser Presence
fieldPresence (ObjectShape properties) fields key =
  case (lookup key properties, Fields.lookup (Key.fromText key) fields) of
    (Just property, Just value) | value /= Null -> inspect property value
    _ -> pure MissingEvidence
fieldPresence _ _ _ = pure MissingEvidence

inspect :: Shape -> Value -> Parser Presence
inspect shape value = case (shape, value) of
  (TextShape, String _) -> pure Evidence
  (IntegerShape, Number number)
    | Just _ <- (Scientific.toBoundedInteger number :: Maybe Int64) -> pure Evidence
  (NumberShape, Number _) -> pure Evidence
  (NumberOrTextShape, Number _) -> pure Evidence
  (NumberOrTextShape, String _) -> pure Evidence
  (BooleanShape, Bool _) -> pure Evidence
  (UnspecifiedShape, _) -> pure Evidence
  (DynamicObject, Object fields) -> pure (if Fields.null fields then MissingEvidence else Evidence)
  (ObjectOrTextShape, Object _) -> inspect DynamicObject value
  (ObjectOrTextShape, String _) -> pure Evidence
  (ArrayShape item, Array items)
    | null items -> pure EmptyCollection
    | otherwise -> do
        presence <- traverse (inspect item) items
        pure (if Evidence `elem` presence then Evidence else MissingEvidence)
  (ObjectShape properties, Object fields) -> do
    contents <- traverse (checkField fields) properties
    pure (if any (/= MissingEvidence) contents then Evidence else MissingEvidence)
  _ -> fail ("Unexpected JSON type for " ++ shapeName shape)
  where
    checkField fields (key, property) =
      case Fields.lookup (Key.fromText key) fields of
        Just supplied | supplied /= Null -> inspect property supplied
        _ -> pure MissingEvidence

shapeName :: Shape -> String
shapeName shape = case shape of
  TextShape -> "text"
  IntegerShape -> "integer"
  NumberShape -> "number"
  NumberOrTextShape -> "number or text"
  BooleanShape -> "boolean"
  UnspecifiedShape -> "unspecified JSON"
  DynamicObject -> "object"
  ObjectOrTextShape -> "object or text"
  ArrayShape _ -> "array"
  ObjectShape _ -> "object"
