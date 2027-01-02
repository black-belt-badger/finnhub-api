{-# LANGUAGE OverloadedStrings #-}

-- | A small, bounded HTTP/1.1 fixture peer. Never binds beyond loopback.
module HttpFixture
  ( Captured (..), withPeer, serve, capture, assertJsonPost, reply, replyWithLength, tested
  ) where

import Control.Concurrent.Async (link, withAsync)
import Control.Exception (bracket)
import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as C
import Data.Aeson (Value, eitherDecodeStrict')
import Data.Char (toLower)
import Network.HTTP.Types.URI (Query, parseQuery)
import Network.Socket hiding (socket)
import qualified Network.Socket as Socket
import qualified Network.Socket.ByteString as S
import System.Timeout (timeout)
import Test.Hspec (Expectation, shouldBe)

data Captured = Captured
  { requestVerb :: B.ByteString
  , requestPath :: B.ByteString
  , requestParameters :: Query
  , requestHeaders :: [(B.ByteString, B.ByteString)]
  , capturedBody :: B.ByteString
  } deriving (Eq, Show)

tested :: IO () -> IO ()
tested action = do
  result <- timeout 10000000 action
  unless (result == Just ()) (fail "loopback test timed out")

withPeer :: (Socket -> IO ()) -> (Int -> IO a) -> IO a
withPeer server use = bracket (Socket.socket AF_INET Stream defaultProtocol) close $ \listener -> do
  bind listener (SockAddrInet 0 (tupleToHostAddress (127, 0, 0, 1)))
  listen listener 8
  port <- socketPort listener
  withAsync (server listener) $ \peer -> link peer >> use (fromIntegral port)

serve :: Socket -> (Socket -> Captured -> IO ()) -> IO ()
serve listener use = bracket (fst <$> accept listener) close $ \socket -> capture socket >>= use socket

capture :: Socket -> IO Captured
capture socket = headers B.empty
  where
    headers bytes
      | not (B.null trailer) = case map (C.takeWhile (/= '\r')) (C.lines headerBytes) of
          first : headerLines
            | [verb, target, "HTTP/1.1"] <- C.words first -> do
                let parsed = map header headerLines
                    (path, query) = C.break (== '?') target
                len <- case lookup "content-length" parsed of
                  Nothing -> pure 0
                  Just value | Just (n, "") <- C.readInt value, n >= 0, n <= 65536 -> pure n
                  _ -> fail "invalid fixture request length"
                body <- readBody len (B.drop 4 trailer)
                pure (Captured verb path (parseQuery query) parsed body)
          _ -> fail "invalid fixture request line"
      | B.length bytes >= 16384 = fail "fixture headers exceeded limit"
      | otherwise = receive >>= headers . (bytes <>)
      where (headerBytes, trailer) = B.breakSubstring "\r\n\r\n" bytes
    header line = let (key, value) = C.break (== ':') line
      in (C.map toLower key, C.dropWhile (== ' ') (B.drop 1 value))
    readBody len bytes
      | B.length bytes >= len = pure (B.take len bytes)
      | otherwise = receive >>= readBody len . (bytes <>)
    receive = do
      chunk <- S.recv socket 4096
      if B.null chunk then fail "unexpected fixture request EOF" else pure chunk

reply :: Socket -> B.ByteString -> [(B.ByteString, B.ByteString)] -> B.ByteString -> IO ()
reply socket status headers bytes = replyWithLength socket status headers (B.length bytes) bytes

replyWithLength :: Socket -> B.ByteString -> [(B.ByteString, B.ByteString)] -> Int -> B.ByteString -> IO ()
replyWithLength socket status headers len bytes = S.sendAll socket
  ("HTTP/1.1 " <> status <> "\r\nConnection: close\r\nContent-Length: " <> C.pack (show len) <> "\r\n"
    <> B.concat [key <> ": " <> value <> "\r\n" | (key, value) <- headers] <> "\r\n" <> bytes)

assertJsonPost :: B.ByteString -> Value -> Captured -> Expectation
assertJsonPost path body request = do
  requestVerb request `shouldBe` "POST"
  requestPath request `shouldBe` path
  requestParameters request `shouldBe` []
  lookup "x-finnhub-token" (requestHeaders request) `shouldBe` Just "test-only"
  lookup "content-type" (requestHeaders request) `shouldBe` Just "application/json"
  eitherDecodeStrict' (capturedBody request) `shouldBe` Right body
