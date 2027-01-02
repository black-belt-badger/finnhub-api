{-# LANGUAGE OverloadedStrings #-}

-- Compare an explicitly supplied local Swagger document with the reviewed
-- projection. This executable has no network operations.
module Main (main) where

import Control.Monad (unless, when)
import Data.Aeson (Value (..), withObject, (.:), (.:?), (.!=))
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as Fields
import Data.Aeson.Parser.Internal (jsonWith)
import Data.Aeson.Types (Object, Parser, parseEither)
import Data.Attoparsec.ByteString.Char8 (endOfInput, parseOnly, skipSpace)
import qualified Data.ByteString as B
import Data.Char (isSpace)
import Data.List (sort)
import qualified Data.Text as T
import qualified Data.Text.IO as T
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [source, snapshot] -> do
      input <- B.readFile source
      expected <- T.lines <$> T.readFile snapshot
      parsed <- either fail pure (parseOnly (jsonWith uniqueObject <* skipSpace <* endOfInput) input)
      actual <- either fail pure (parseEither projection parsed)
      projected <- traverse providerColumns expected
      let removed = filter (`notElem` actual) projected
          added = filter (`notElem` projected) actual
      unless (length actual == length projected && null removed && null added) $
        fail (unlines ("Provider projection changed" : map (("- " ++) . show) removed ++ map (("+ " ++) . show) added))
      putStrLn ("Checked " ++ show (length actual) ++ " provider operations")
    _ -> fail "Usage: CheckProviderSnapshot local-swagger.json coverage.tsv"

uniqueObject :: [(Key.Key, Value)] -> Either String Object
uniqueObject = foldl insert (Right Fields.empty)
  where
    insert result (key, value) = do
      entries <- result
      case Fields.lookup key entries of
        Nothing -> pure (Fields.insert key value entries)
        Just prior
          | key == "InstitutionalPortfolio" && prior == value -> pure entries
          | key == "InstitutionalPortfolio" -> Left "Conflicting InstitutionalPortfolio definitions"
          | otherwise -> Left ("Unexpected duplicate JSON key: " ++ show key)

providerColumns :: T.Text -> IO [T.Text]
providerColumns line = case T.splitOn "\t" line of
  [identifier, verb, path, menu, premium, _, parameters, _, _] ->
    pure [identifier, verb, path, menu, premium, parameters]
  _ -> fail ("Invalid coverage row: " ++ T.unpack line)

projection :: Value -> Parser [[T.Text]]
projection = withObject "Swagger document" $ \doc -> do
  paths <- doc .: "paths"
  menu <- doc .: "orders"
  extras <- doc .: "extraDocs"
  checkActions extras
  concat <$> traverse (pathRows menu) (Fields.toList paths)

pathRows :: [T.Text] -> (Key.Key, Value) -> Parser [[T.Text]]
pathRows menu (key, value) = withObject "Swagger path" operations value
  where
    path = Key.toText key
    operations = traverse row . Fields.toList
    row (method, definition) = withObject "Swagger operation" (fields method) definition
    fields method operation = do
      identifier <- operation .: "operationId"
      parameters <- operation .:? "parameters" .!= []
      names <- traverse queryName parameters
      premium <- operation .:? "premium" .!= ("" :: T.Text)
      when (path == "/global-filings/download" && Fields.lookup "responses" operation /= Just Null) $
        fail "The filing download response is no longer null; review opaque-mode evidence"
      let menuStatus = if path `elem` menu then "Listed" else "OutsideMenu"
          premiumStatus = if T.null premium then "unmarked" else "premium"
      pure [identifier, T.toUpper (Key.toText method), path, menuStatus, premiumStatus, T.intercalate "," (sort (concat names))]

queryName :: Value -> Parser [T.Text]
queryName = withObject "Swagger parameter" $ \param -> do
  location <- param .: "in"
  name <- param .: "name"
  required <- param .:? "required" .!= False
  pure [name <> if required then "*" else "" | location == ("query" :: T.Text)]

checkActions :: [Value] -> Parser ()
checkActions sections = do
  groups <- traverse (withObject "guide section" (.: "subSection")) sections
  let entries = concat groups
  mapM_ (checkFamily entries)
    [ ("websocket-trades", "subscribe", "unsubscribe")
    , ("websocket-news", "subscribe-news", "unsubscribe-news")
    , ("websocket-press-releases", "subscribe-pr", "unsubscribe-pr")
    ]
  where
    checkFamily entries (family, subscribe, unsubscribe) = do
      matching <- traverse (withObject "guide entry" (\entry -> do
        slug <- entry .: "urlId"
        pure [entry | slug == (family :: T.Text)])) entries
      case concat matching of
        [entry] -> do
          samples <- entry .: "sampleCode"
          javascript <- samples .: "javascript"
          let hasAction action = ("'type':'" <> action <> "','symbol':") `T.isInfixOf` T.filter (not . isSpace) javascript
          unless (hasAction subscribe && hasAction unsubscribe) $
            fail ("Provider command samples changed for " ++ T.unpack family)
        _ -> fail ("Missing or repeated stream family " ++ T.unpack family)
