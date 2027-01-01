{-# LANGUAGE TemplateHaskell #-}

module PublicExports (publicExports) where

import Data.Char (isSpace)
import qualified Finnhub
import Language.Haskell.TH
import Language.Haskell.TH.Syntax (addDependentFile, lift)

-- Read only the explicit export header. Resolve every name through the
-- compiled library, including the children of entries exported with (..).
publicExports :: [(String, [String])]
publicExports = $(do
  let source = "src/Finnhub.hs"
  addDependentFile source
  contents <- runIO (readFile source)
  let header = dropWhile (/= "module Finnhub") (lines contents)
      entries = takeWhile ((/= ") where") . dropWhile isSpace) (drop 1 header)
      exportEntry line =
        dropWhile isSpace <$> case dropWhile isSpace line of
          '(' : rest -> Just rest
          ',' : rest -> Just rest
          _ -> Nothing
      parse line = case exportEntry line of
        Just entry | not (null entry) -> pure (words entry)
        _ -> fail ("Unexpected Finnhub export entry " ++ line)
      conNames constructor = case constructor of
        NormalC name _ -> [name]
        RecC name fields -> name : [field | (field, _, _) <- fields]
        InfixC _ name _ -> [name]
        ForallC _ _ inner -> conNames inner
        GadtC names _ _ -> names
        RecGadtC names fields _ -> names ++ [field | (field, _, _) <- fields]
      lookupBinding lookupName name = lookupName ("Finnhub." ++ name)
      requireBinding lookupName name = lookupBinding lookupName name >>= maybe
        (fail ("Missing public Finnhub binding " ++ name)) pure
      expand entry = case entry of
        [name] -> do
          value <- lookupBinding lookupValueName name
          case value of
            Just _ -> pure (name, [name])
            Nothing -> do
              parent <- requireBinding lookupTypeName name
              pure (name, [nameBase parent])
        [name, "(..)"] -> do
          parent <- requireBinding lookupTypeName name
          info <- reify parent
          children <- case info of
            TyConI (DataD _ _ _ _ constructors _) -> pure (concatMap conNames constructors)
            TyConI (NewtypeD _ _ _ _ constructor _) -> pure (conNames constructor)
            _ -> fail ("Unsupported Finnhub export with children " ++ name)
          exported <- traverse (requireBinding lookupValueName . nameBase) children
          pure (name, name : filter (/= name) (map nameBase exported))
        _ -> fail ("Unsupported Finnhub export " ++ unwords entry)
  case entries of
    [] -> fail "Missing explicit Finnhub export header"
    _ -> lift =<< (traverse expand =<< traverse parse entries))
