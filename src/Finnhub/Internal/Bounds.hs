module Finnhub.Internal.Bounds (isSuccessStatus, positivePage) where

-- The supported endpoints declare HTTP 200 as their success response.
{-@ isSuccessStatus :: status:Int -> {ok:Bool | ok <=> status == 200} @-}
isSuccessStatus :: Int -> Bool
isSuccessStatus status = status == 200

{-@ positivePage :: Int -> Maybe {page:Int | page >= 1} @-}
positivePage :: Int -> Maybe Int
positivePage page
  | page >= 1 = Just page
  | otherwise = Nothing
