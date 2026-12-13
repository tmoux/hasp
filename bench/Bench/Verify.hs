{-# LANGUAGE OverloadedStrings #-}

module Bench.Verify (
  verifyAll,
  printCompileStats,
) where

import Baselines.AlexHappy.ArithParser (arithAlexHappy)
import Baselines.AlexHappy.CsvParser (csvAlexHappy)
import Baselines.AlexHappy.DyckParser (dyckAlexHappy)
import Baselines.AlexHappy.HttpParser (httpAlexHappy)
import Baselines.AlexHappy.JsonParser (jsonAlexHappy)
import Baselines.AlexHappy.PgnParser (pgnAlexHappy)
import Baselines.AlexHappy.PpmParser (ppmAlexHappy)
import Baselines.AlexHappy.PromParser (promAlexHappy)
import Baselines.AlexHappy.SexpParser (sexpAlexHappy)
import Baselines.AlexHappy.TomlParser (tomlAlexHappy)
import Baselines.Attoparsec (
  arithAttoparsec,
  csvAttoparsec,
  dyckAttoparsec,
  httpAttoparsec,
  jsonAttoparsec,
  pgnAttoparsec,
  ppmAttoparsec,
  promAttoparsec,
  sexpAttoparsec,
  tomlAttoparsec,
 )
import Baselines.Flatparse (
  arithFlatparse,
  csvFlatparse,
  dyckFlatparse,
  httpFlatparse,
  jsonFlatparse,
  pgnFlatparse,
  ppmFlatparse,
  promFlatparse,
  sexpFlatparse,
  tomlFlatparse,
 )
import Baselines.Megaparsec (
  arithMegaparsec,
  csvMegaparsec,
  dyckMegaparsec,
  httpMegaparsec,
  jsonMegaparsec,
  pgnMegaparsec,
  ppmMegaparsec,
  promMegaparsec,
  sexpMegaparsec,
  tomlMegaparsec,
 )
import Baselines.Parsec (
  arithParsec,
  csvParsec,
  dyckParsec,
  httpParsec,
  jsonParsec,
  pgnParsec,
  ppmParsec,
  promParsec,
  sexpParsec,
  tomlParsec,
 )
import Bench.CsvGen (genCsv)
import Bench.RealWorldGen (genHttp, genProm, genToml)
import Control.Monad (forM_, unless)
import Data.Bifunctor (first)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Hasp (ParseError, prettyParseError)
import HaspCompiled (
  BenchCompileStat (..),
  arithFused,
  arithUnfused,
  benchCompileStats,
  csvFused,
  csvUnfused,
  dyckFused,
  dyckUnfused,
  httpFused,
  httpUnfused,
  jsonFused,
  jsonUnfused,
  pgnFused,
  pgnUnfused,
  ppmFused,
  ppmUnfused,
  promFused,
  promUnfused,
  sexpFused,
  sexpUnfused,
  tomlFused,
  tomlUnfused,
 )
import System.Exit (exitFailure)
import Text.Printf (printf)

wrapHasp :: (ByteString -> Either ParseError b) -> ByteString -> Either String b
wrapHasp f bs = first (prettyParseError bs) (f bs)

checkSuite :: (Eq a, Show a) => String -> ByteString -> [(String, ByteString -> Either String a)] -> IO Bool
checkSuite suiteName inp parsers = do
  putStrLn $ "=== Verifying " <> suiteName <> " (" <> show (BS.length inp) <> " bytes) ==="
  let results = [(nm, fn inp) | (nm, fn) <- parsers]
  case results of
    [] -> pure True
    ((refName, refRes) : rest) -> case refRes of
      Left err -> do
        putStrLn $ "  [FAIL] reference (" <> refName <> ") failed:\n" <> err
        pure False
      Right expected -> do
        putStrLn $ "  [OK] " <> refName <> " => " <> show expected
        okAll <-
          fmap and $
            mapM
              ( \(nm, res) -> case res of
                  Left err -> do
                    putStrLn $ "  [FAIL] " <> nm <> " errored:\n" <> err
                    pure False
                  Right actual
                    | actual == expected -> do
                        putStrLn $ "  [OK] " <> nm <> " => " <> show actual
                        pure True
                    | otherwise -> do
                        putStrLn $ "  [MISMATCH] " <> nm <> ": got " <> show actual <> ", expected " <> show expected
                        pure False
              )
              rest
        pure okAll

verifyAll :: IO ()
verifyAll = do
  dyckBS <- BS.takeWhile (\w -> w == 40 || w == 41) <$> BS.readFile "bench/data/dyck/dyck.10000"
  sexpBS <- BS.readFile "bench/data/sexp/sexp.262144"
  jsonBS <- BS.readFile "bench/data/json/collect_80.json"
  ppmBS <- BS.readFile "bench/data/ppm/popl2019_twitter_avatar_40x40.ppm"
  let csvBS = genCsv 1000 10
      httpBS = genHttp 200
      tomlBS = genToml 200
      promBS = genProm 100
  arithBS <- BS.readFile "bench/data/intexp/intexp.262144"
  pgnBS <- BS.readFile "bench/data/pgn/1610-1899_125k.pgn"

  checks <-
    sequence
      [ checkSuite
          "dyck (dyck.10000)"
          dyckBS
          [ ("hasp-fused", wrapHasp dyckFused)
          , ("hasp-unfused", wrapHasp dyckUnfused)
          , ("flatparse", dyckFlatparse)
          , ("attoparsec", dyckAttoparsec)
          , ("megaparsec", dyckMegaparsec)
          , ("parsec", dyckParsec)
          , ("alex+happy", dyckAlexHappy)
          ]
      , checkSuite
          "sexp (sexp.262144)"
          sexpBS
          [ ("hasp-fused", wrapHasp sexpFused)
          , ("hasp-unfused", wrapHasp sexpUnfused)
          , ("flatparse", sexpFlatparse)
          , ("attoparsec", sexpAttoparsec)
          , ("megaparsec", sexpMegaparsec)
          , ("parsec", sexpParsec)
          , ("alex+happy", sexpAlexHappy)
          ]
      , checkSuite
          "json (collect_80.json)"
          jsonBS
          [ ("hasp-fused", wrapHasp jsonFused)
          , ("hasp-unfused", wrapHasp jsonUnfused)
          , ("flatparse", jsonFlatparse)
          , ("attoparsec", jsonAttoparsec)
          , ("megaparsec", jsonMegaparsec)
          , ("parsec", jsonParsec)
          , ("alex+happy", jsonAlexHappy)
          ]
      , checkSuite
          "ppm (avatar_40x40.ppm)"
          ppmBS
          [ ("hasp-fused", wrapHasp ppmFused)
          , ("hasp-unfused", wrapHasp ppmUnfused)
          , ("flatparse", ppmFlatparse)
          , ("attoparsec", ppmAttoparsec)
          , ("megaparsec", ppmMegaparsec)
          , ("parsec", ppmParsec)
          , ("alex+happy", ppmAlexHappy)
          ]
      , checkSuite
          "csv (1000x10 RFC4180)"
          csvBS
          [ ("hasp-fused", wrapHasp csvFused)
          , ("hasp-unfused", wrapHasp csvUnfused)
          , ("flatparse", csvFlatparse)
          , ("attoparsec", csvAttoparsec)
          , ("megaparsec", csvMegaparsec)
          , ("parsec", csvParsec)
          , ("alex+happy", csvAlexHappy)
          ]
      , checkSuite
          "arith (intexp.262144)"
          arithBS
          [ ("hasp-fused", wrapHasp arithFused)
          , ("hasp-unfused", wrapHasp arithUnfused)
          , ("flatparse", arithFlatparse)
          , ("attoparsec", arithAttoparsec)
          , ("megaparsec", arithMegaparsec)
          , ("parsec", arithParsec)
          , ("alex+happy", arithAlexHappy)
          ]
      , checkSuite
          "pgn (1610-1899_125k.pgn)"
          pgnBS
          [ ("hasp-fused", wrapHasp pgnFused)
          , ("hasp-unfused", wrapHasp pgnUnfused)
          , ("flatparse", pgnFlatparse)
          , ("attoparsec", pgnAttoparsec)
          , ("megaparsec", pgnMegaparsec)
          , ("parsec", pgnParsec)
          , ("alex+happy", pgnAlexHappy)
          ]
      , checkSuite
          "http (200 pipelined HTTP/1.1 requests)"
          httpBS
          [ ("hasp-fused", wrapHasp httpFused)
          , ("hasp-unfused", wrapHasp httpUnfused)
          , ("flatparse", httpFlatparse)
          , ("attoparsec", httpAttoparsec)
          , ("megaparsec", httpMegaparsec)
          , ("parsec", httpParsec)
          , ("alex+happy", httpAlexHappy)
          ]
      , checkSuite
          "toml (200 sections config)"
          tomlBS
          [ ("hasp-fused", wrapHasp tomlFused)
          , ("hasp-unfused", wrapHasp tomlUnfused)
          , ("flatparse", tomlFlatparse)
          , ("attoparsec", tomlAttoparsec)
          , ("megaparsec", tomlMegaparsec)
          , ("parsec", tomlParsec)
          , ("alex+happy", tomlAlexHappy)
          ]
      , checkSuite
          "prom (100 metric families)"
          promBS
          [ ("hasp-fused", wrapHasp promFused)
          , ("hasp-unfused", wrapHasp promUnfused)
          , ("flatparse", promFlatparse)
          , ("attoparsec", promAttoparsec)
          , ("megaparsec", promMegaparsec)
          , ("parsec", promParsec)
          , ("alex+happy", promAlexHappy)
          ]
      ]

  printCompileStats
  unless (and checks) $ do
    putStrLn "ERROR: One or more benchmark parser verifications failed!"
    exitFailure
  putStrLn "All 10 benchmark suites verified with 100% agreement across all parsers."

printCompileStats :: IO ()
printCompileStats = do
  putStrLn ""
  putStrLn "=== Compile-Time IR & Fused DFA State Metrics (flap Table 1) ==="
  printf "%-10s %8s %8s %12s %13s\n" ("Grammar" :: String) ("DGNF NTs" :: String) ("Loops" :: String) ("Fused Prods" :: String) ("DFA States" :: String)
  putStrLn (replicate 56 '-')
  forM_ benchCompileStats $ \s ->
    printf "%-10s %8d %8d %12d %13d\n" s.bcsName s.bcsNTs s.bcsLoops s.bcsFusedProds s.bcsFusedStates
