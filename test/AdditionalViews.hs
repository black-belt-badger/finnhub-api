{-# LANGUAGE OverloadedStrings #-}

module AdditionalViews (viewCase, postViewCase) where

import Data.Aeson (Value, eitherDecodeStrict')
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as B
import qualified Data.Text as T
import Finnhub
import Finnhub.Typed
import Replay (replayArguments)
import Test.Hspec

viewCase
  :: (Eq a, Show a)
  => T.Text
  -> ([(T.Text, QueryValue)] -> Either ValidationError (Operation (TypedPayload a)))
  -> ByteString -> ByteString -> ByteString
  -> Spec
viewCase identifier builder present absent invalid =
  checkView identifier (builder <$> replayArguments identifier) present absent invalid

postViewCase
  :: (Eq a, Show a)
  => T.Text -> Either ValidationError (Operation (TypedPayload a))
  -> ByteString -> ByteString -> ByteString
  -> Spec
postViewCase identifier operation = checkView identifier (pure operation)

checkView
  :: (Eq a, Show a)
  => T.Text -> IO (Either ValidationError (Operation (TypedPayload a)))
  -> ByteString -> ByteString -> ByteString
  -> Spec
checkView identifier build present absent invalid = it (T.unpack identifier) $ do
  operation <- build >>= either (fail . show) pure
  operationId (requestContract (describeRequest operation)) `shouldBe` identifier
  expected <- either fail pure (eitherDecodeStrict' present :: Either String Value)
  case interpretResponse operation 200 present of
    Right (Observed view) -> typedJSON view `shouldBe` expected
    other -> expectationFailure ("Meaningful fixture: " ++ show other)
  case interpretResponse operation 200 absent of
    Right Inconclusive -> pure ()
    Right (ExplicitNoData view) -> Right (typedJSON view) `shouldBe` eitherDecodeStrict' absent
    Right (InconclusiveWith view) -> Right (typedJSON view) `shouldBe` eitherDecodeStrict' absent
    -- Some result types classify an object with known metadata as observed.
    Right (Observed view) -> Right (typedJSON view) `shouldBe` eitherDecodeStrict' absent
    Left problem -> expectationFailure ("Sparse fixture " ++ B.unpack absent ++ ": " ++ show problem)
  case interpretResponse operation 200 invalid of
    Left (ResponseShapeMismatch _) -> pure ()
    other -> expectationFailure ("Wrong-type fixture: " ++ show other)
