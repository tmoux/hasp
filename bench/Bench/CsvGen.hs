{-# LANGUAGE OverloadedStrings #-}

module Bench.CsvGen (
  genCsv,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BL

-- | Deterministically generate an RFC 4180 CSV document with @nRows@ rows and
-- @nCols@ columns, mixing numeric fields, plain text fields, and quoted fields
-- containing commas and escaped double quotes (@""@), terminated by @\r\n@.
genCsv :: Int -> Int -> ByteString
genCsv nRows nCols = BL.toStrict $ B.toLazyByteString $ mconcat [genRow r | r <- [0 .. nRows - 1]]
 where
  genRow r =
    mconcat
      [ (if c > 0 then B.char7 ',' else mempty) <> genCell r c
      | c <- [0 .. nCols - 1]
      ]
      <> B.byteString "\r\n"

  genCell r c = case (r + c) `mod` 4 of
    0 -> B.intDec (r * 31 + c * 17 + 100)
    1 -> B.byteString "alpha_beta_" <> B.intDec (r `mod` 97)
    2 -> B.byteString "\"hello, \"\"world\"\" " <> B.intDec c <> B.char7 '"'
    _ -> B.byteString "\"quoted \"\"esc\"\" val\""
