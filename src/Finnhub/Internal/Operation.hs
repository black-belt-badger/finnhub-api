{-# LANGUAGE OverloadedStrings #-}

module Finnhub.Internal.Operation
  ( Method (..)
  , ResponseKind (..)
  , Contract (..)
  , Access (..)
  , Lifecycle (..)
  , Request
  , requestContract
  , requestQuery
  , requestBody
  , Operation
  , describeRequest
  , projectOperation
  , Response (..)
  , ResponseError (..)
  , interpretResponse
  , ValidationError (..)
  , checkedText
  , wireDate
  , jsonOperation
  , checkedJsonOperation
  , opaqueOperation
  , JsonStep (..)
  , uniqueJsonMembers
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict')
import Data.Aeson.Decoding.ByteString (bsToTokens)
import Data.Aeson.Decoding.Tokens (TkArray (..), TkRecord (..), Tokens (..))
import Data.Aeson.Key (Key)
import qualified Data.Aeson.KeyMap as Fields
import Data.Aeson.Types (Parser, parseEither)
import Data.ByteString (ByteString)
import Data.Char (isControl)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Time.Calendar (Day, toGregorian)
import Data.Time.Format (defaultTimeLocale, formatTime)
import Finnhub.Internal.Bounds (isSuccessStatus)

data Method = GET | POST
  deriving (Eq, Show)

data ResponseKind = JSON | Opaque
  deriving (Eq, Show)

-- | Access evidence and provider lifecycle are independent of construction.
data Access = FreeWithinLimits | AccessUnconfirmed | Paid | ApprovalRequired
  deriving (Eq, Show)

data Lifecycle = Listed | OutsideMenu
  deriving (Eq, Show)

-- | Public description of a pure operation. Paths are relative to
-- <Finnhub.html#v:restPrefix restPrefix>.
-- The offline and live columns record distinct evidence.
data Contract = Contract
  { operationId :: Text
  , method :: Method
  , pathSegments :: [Text]
  , family :: Text
  , responseKind :: ResponseKind
  , access :: Access
  , lifecycle :: Lifecycle
  , accessSource :: Text
  , accessAsOf :: Text
  , offlineEvidence :: Text
  , liveEvidence :: Text
  } deriving (Eq, Show)

data Request = Request
  { requestContract :: Contract
  , requestQuery :: [(Text, Text)]
  , requestBody :: Maybe Value
  } deriving (Eq, Show)

data Operation a = Operation Request (ByteString -> Either ResponseError (Response a))

describeRequest :: Operation a -> Request
describeRequest (Operation request _) = request

-- | 'ExplicitNoData' can carry metadata such as the page or elapsed time.
-- 'Inconclusive' means the supplied payload lacked evidence of the result.
-- 'InconclusiveWith' retains information that does not establish a result.
data Response a = Observed a | ExplicitNoData a | Inconclusive | InconclusiveWith a
  deriving (Eq, Show)

-- Keep the request and its evidence classification when refining a payload.
projectOperation :: (a -> Parser b) -> Operation a -> Operation b
projectOperation project (Operation request decode) = Operation request $ \bytes -> do
  response <- decode bytes
  case response of
    Observed value -> Observed <$> parse value
    ExplicitNoData value -> ExplicitNoData <$> parse value
    InconclusiveWith value -> InconclusiveWith <$> parse value
    Inconclusive -> Right Inconclusive
  where
    parse = either (Left . ResponseShapeMismatch) Right . parseEither project

data ResponseError
  = AuthenticationFailed
  | AccessDenied
  | RateLimited
  | ServiceFailure Int
  | UnexpectedStatus Int
  | ProviderFailure Value
  | MalformedJson String
  | ResponseShapeMismatch String
  deriving (Eq, Show)

-- | HTTP status is classified before the body is examined.
interpretResponse :: Operation a -> Int -> ByteString -> Either ResponseError (Response a)
interpretResponse (Operation _ decodeBody) status bytes
  | isSuccessStatus status = decodeBody bytes
  | otherwise = Left $ case status of
      401 -> AuthenticationFailed
      403 -> AccessDenied
      429 -> RateLimited
      _ | status >= 500 && status < 600 -> ServiceFailure status
        | otherwise -> UnexpectedStatus status

data ValidationError
  = BlankInput Text
  | SurroundingWhitespace Text
  | ControlCharacter Text
  | InvalidInput Text
  | DuplicateInput Text
  | TooManyValues Text
  | ReversedDates
  deriving (Eq, Show)

checkedText :: Text -> Text -> Either ValidationError Text
checkedText field value
  | Text.null stripped = Left (BlankInput field)
  | stripped /= value = Left (SurroundingWhitespace field)
  | Text.any isControl value = Left (ControlCharacter field)
  | otherwise = Right value
  where stripped = Text.strip value

wireDate :: Text -> Day -> Either ValidationError Text
wireDate label day =
  let (year, _, _) = toGregorian day
  in if year >= 1 && year <= 9999
       then Right (Text.pack (formatTime defaultTimeLocale "%04Y-%m-%d" day))
       else Left (InvalidInput label)

jsonOperation
  :: Contract
  -> [(Text, Text)]
  -> Maybe Value
  -> (Value -> Parser (Response a))
  -> Operation a
jsonOperation = checkedJsonOperation (const (Right ()))

checkedJsonOperation
  :: (ByteString -> Either String ())
  -> Contract
  -> [(Text, Text)]
  -> Maybe Value
  -> (Value -> Parser (Response a))
  -> Operation a
checkedJsonOperation checkMembers contract query body interpret =
  Operation (Request contract query body) $ \bytes ->
    case eitherDecodeStrict' bytes of
      Left err -> Left (MalformedJson err)
      Right value
        | isProviderError value -> Left (ProviderFailure value)
        | otherwise ->
            either (Left . ResponseShapeMismatch) Right
              (checkMembers bytes >> parseEither interpret value)

opaqueOperation :: Contract -> [(Text, Text)] -> Operation ByteString
opaqueOperation contract query =
  Operation (Request contract query Nothing) $ \bytes ->
    case eitherDecodeStrict' bytes of
      Right value
        | isCompleteErrorEnvelope value
        , Right () <- uniqueJsonMembers (\_ _ -> True) bytes ->
            Left (ProviderFailure value)
      _ -> Right (Observed bytes)

isCompleteErrorEnvelope :: Value -> Bool
isCompleteErrorEnvelope value@(Object fields)
  | Fields.size fields == 1, isProviderError value =
      case Fields.lookup "error" fields of
        Just (Object details) -> case Fields.lookup "message" details of
          Nothing -> Fields.size details == 1
          Just (String message) -> Fields.size details == 2 && nonblank message
          _ -> False
        _ -> True
isCompleteErrorEnvelope _ = False

isProviderError :: Value -> Bool
isProviderError (Object fields) = case Fields.lookup "error" fields of
  Just (String message) -> nonblank message
  Just (Object details) -> case Fields.lookup "code" details of
    Just (Number _) -> True
    Just (String code) -> nonblank code
    _ -> False
  _ -> False
isProviderError _ = False

nonblank :: Text -> Bool
nonblank = not . Text.null . Text.strip

-- | Decoded member names, including Unicode escapes, are compared before
-- Aeson collapses repeated entries into a key map.
data JsonStep = Member Key | Element
  deriving (Eq)

uniqueJsonMembers :: ([JsonStep] -> Key -> Bool) -> ByteString -> Either String ()
uniqueJsonMembers shouldCheck bytes = () <$ walkTokens shouldCheck [] (bsToTokens bytes)

-- Use the tokenizer's continuation so the comparison applies to members of
-- the same object only. The caller separately checks complete JSON syntax.
walkTokens :: ([JsonStep] -> Key -> Bool) -> [JsonStep] -> Tokens k String -> Either String k
walkTokens shouldCheck path tokens = case tokens of
  TkLit _ next -> Right next
  TkText _ next -> Right next
  TkNumber _ next -> Right next
  TkErr err -> Left err
  TkArrayOpen items -> walkArray items
  TkRecordOpen entries -> walkRecord [] entries
  where
    walkArray (TkItem item) = walkTokens shouldCheck (Element : path) item >>= walkArray
    walkArray (TkArrayEnd next) = Right next
    walkArray (TkArrayErr err) = Left err

    walkRecord seen (TkPair key value)
      | key `elem` seen = Left ("Duplicate JSON member: " ++ show key)
      | otherwise =
          let keys = if shouldCheck path key then key : seen else seen
          in walkTokens shouldCheck (Member key : path) value >>= walkRecord keys
    walkRecord _ (TkRecordEnd next) = Right next
    walkRecord _ (TkRecordErr err) = Left err
