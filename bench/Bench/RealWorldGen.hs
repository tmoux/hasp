{-# LANGUAGE OverloadedStrings #-}

module Bench.RealWorldGen (
  genHttp,
  genToml,
  genProm,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL

-- | Deterministically generate @nReqs@ pipelined HTTP/1.1 requests with realistic
-- methods, targets, and 6-10 headers per request.
genHttp :: Int -> ByteString
genHttp nReqs = BL.toStrict $ B.toLazyByteString $ mconcat [genReq i | i <- [0 .. nReqs - 1]]
 where
  methods = ["GET", "POST", "PUT", "DELETE", "PATCH", "HEAD", "OPTIONS"]
  paths =
    [ "/api/v1/users?limit=50&offset="
    , "/v2/orders/checkout?session=abc123&id="
    , "/static/assets/bundle.min.js?v="
    , "/healthz?check="
    , "/graphql?op=GetProfile&req="
    ]
  genReq i =
    let m = methods !! (i `mod` length methods)
        p = paths !! (i `mod` length paths)
        ver = if i `mod` 10 == 0 then "HTTP/1.0" else "HTTP/1.1"
     in B.byteString m
          <> B.char7 ' '
          <> B.byteString p
          <> B.intDec i
          <> B.char7 ' '
          <> B.byteString ver
          <> B.byteString "\r\n"
          <> B.byteString "Host: api-edge-"
          <> B.intDec (i `mod` 16)
          <> B.byteString ".example.com:8443\r\n"
          <> B.byteString "User-Agent: Mozilla/5.0 (X11; Linux x86_64) AppleWebKit/537.36 Chrome/131.0.0.0\r\n"
          <> B.byteString "Accept: application/json, text/plain;q=0.9, */*;q=0.8\r\n"
          <> B.byteString "Accept-Encoding: gzip, deflate, br, zstd\r\n"
          <> B.byteString "Connection: keep-alive\r\n"
          <> B.byteString "X-Request-Id: req-"
          <> B.intDec (i * 7919 + 42)
          <> B.byteString "-trace-us-west-2\r\n"
          <> ( if i `mod` 2 == 0
                 then B.byteString "Authorization: Bearer eyJhbGciOiJIUzI1NiIsInR5cCI6IkpXVCJ9.payload\r\nContent-Type: application/json; charset=utf-8\r\n"
                 else mempty
             )
          <> B.byteString "Cache-Control: no-cache, no-store, must-revalidate\r\n"
          <> B.byteString "\r\n"

-- | Deterministically generate a realistic TOML configuration file with @nSections@
-- sections containing comments, strings, integers, booleans, and nested arrays.
genToml :: Int -> ByteString
genToml nSections = BL.toStrict $ B.toLazyByteString $ mconcat [genSec i | i <- [0 .. nSections - 1]]
 where
  genSec i =
    B.byteString "# Auto-generated service configuration block "
      <> B.intDec i
      <> B.byteString "\n[service.node_"
      <> B.intDec i
      <> B.byteString ".runtime]\n"
      <> B.byteString "name = \"worker-cluster-"
      <> B.intDec i
      <> B.byteString "\\nprod\"\n"
      <> B.byteString "port = "
      <> B.intDec (8000 + (i `mod` 1000))
      <> B.byteString "\n"
      <> B.byteString "retries = "
      <> B.intDec (if i `mod` 3 == 0 then -1 else i `mod` 7)
      <> B.byteString "\n"
      <> B.byteString "enabled = "
      <> B.byteString (if i `mod` 2 == 0 then "true" else "false")
      <> B.byteString "\n"
      <> B.byteString "true_flag = "
      <> B.byteString (if i `mod` 3 == 0 then "false" else "true")
      <> B.byteString "\n"
      <> B.byteString "endpoints = [\"https://s1.internal\", \"https://s2.internal\", [10, 20, "
      <> B.intDec (i `mod` 97)
      <> B.byteString "]]\n"
      <> B.byteString "weights = [1, 2, 4, 8, 16]\n\n"

-- | Deterministically generate a Prometheus text exposition payload with @nMetrics@
-- metric families (each with HELP/TYPE comments and 5 labeled samples).
genProm :: Int -> ByteString
genProm nMetrics = BL.toStrict $ B.toLazyByteString $ mconcat [genFamily i | i <- [0 .. nMetrics - 1]]
 where
  methods = ["GET", "POST", "PUT", "DELETE", "PATCH"]
  statuses = ["200", "201", "204", "404", "500"]
  genFamily i =
    B.byteString "# HELP http_server_requests_total_"
      <> B.intDec i
      <> B.byteString " Total number of handled HTTP requests.\n"
      <> B.byteString "# TYPE http_server_requests_total_"
      <> B.intDec i
      <> B.byteString " counter\n"
      <> mconcat [genSample i j | j <- [0 .. 4]]
      <> B.byteString "process_cpu_seconds_total "
      <> B.intDec (i * 3 + 1)
      <> B.byteString ".25\n"
  genSample i j =
    B.byteString "http_server_requests_total_"
      <> B.intDec i
      <> B.byteString "{method=\""
      <> B.byteString (methods !! j)
      <> B.byteString "\",status=\""
      <> B.byteString (statuses !! j)
      <> B.byteString "\",handler=\"/api/v1/resource/"
      <> B.intDec ((i + j) `mod` 32)
      <> B.byteString "\",region=\"us-west-2\"} "
      <> B.intDec (i * 100 + j * 17)
      <> B.byteString ".5 "
      <> B.intDec (1700000000 + i * 10 + j)
      <> B.char7 '\n'
