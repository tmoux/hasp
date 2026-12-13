{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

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
import Bench.Verify (printCompileStats, verifyAll)
import Control.DeepSeq (NFData)
import Criterion.Main (Benchmark, bench, bgroup, defaultMain, nf)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Hasp (ParseError, prettyParseError)
import HaspCompiled (
  arithFused,
  arithUnfused,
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
import System.Environment (getArgs)

mustHasp :: (ByteString -> Either ParseError a) -> ByteString -> a
mustHasp f bs = case f bs of
  Left err -> error (prettyParseError bs err)
  Right !v -> v

mustStr :: (ByteString -> Either String a) -> ByteString -> a
mustStr f bs = case f bs of
  Left err -> error err
  Right !v -> v

benchParser :: (NFData a) => String -> (ByteString -> a) -> ByteString -> Benchmark
benchParser name f bs = bench name (nf f bs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["--verify"] -> verifyAll
    ["--stats"] -> printCompileStats
    ["--dump-corpora", dir] -> dumpCorpora dir
    _ -> runCriterion

dumpCorpora :: FilePath -> IO ()
dumpCorpora dir = do
  BS.writeFile (dir <> "/csv_4k.csv") (genCsv 4000 10)
  BS.writeFile (dir <> "/http_1k.http") (genHttp 1000)
  BS.writeFile (dir <> "/toml_1k.toml") (genToml 1000)
  BS.writeFile (dir <> "/prom_500.prom") (genProm 500)
  putStrLn ("Dumped generated corpora to " <> dir)

runCriterion :: IO ()
runCriterion = do
  -- Primary throughput corpora (sized ~150KB - 500KB for fast, low-noise Criterion runs)
  !dyck30k <- BS.takeWhile (\w -> w == 40 || w == 41) <$> BS.readFile "bench/data/dyck/dyck.30000"
  !sexp256k <- BS.readFile "bench/data/sexp/sexp.262144"
  !json80 <- BS.readFile "bench/data/json/collect_80.json"
  !ppm160 <- BS.readFile "bench/data/ppm/popl2019_twitter_avatar_160x160.ppm"
  let !csv4k = genCsv 4000 10
      !http1k = genHttp 1000
      !toml1k = genToml 1000
      !prom500 = genProm 500
  !arith256k <- BS.readFile "bench/data/intexp/intexp.262144"
  !pgn250k <- BS.readFile "bench/data/pgn/1610-1899_250k.pgn"

  -- Linear scaling corpora
  !sexp512k <- BS.readFile "bench/data/sexp/sexp.524288"
  !sexp1m <- BS.readFile "bench/data/sexp/sexp.1048576"
  !sexp2m <- BS.readFile "bench/data/sexp/sexp.2097152"

  !pgn125k <- BS.readFile "bench/data/pgn/1610-1899_125k.pgn"
  !pgn500k <- BS.readFile "bench/data/pgn/1610-1899_500k.pgn"
  !pgn1m <- BS.readFile "bench/data/pgn/1610-1899_1MB.pgn"

  !json20 <- BS.readFile "bench/data/json/collect_20.json"
  !json40 <- BS.readFile "bench/data/json/collect_40.json"
  !json160 <- BS.readFile "bench/data/json/collect_160.json"

  defaultMain
    [ bgroup
        "throughput"
        [ bgroup
            ("dyck-" <> show (BS.length dyck30k) <> "B")
            [ benchParser "hasp-fused" (mustHasp dyckFused) dyck30k
            , benchParser "hasp-unfused" (mustHasp dyckUnfused) dyck30k
            , benchParser "flatparse" (mustStr dyckFlatparse) dyck30k
            , benchParser "attoparsec" (mustStr dyckAttoparsec) dyck30k
            , benchParser "megaparsec" (mustStr dyckMegaparsec) dyck30k
            , benchParser "parsec" (mustStr dyckParsec) dyck30k
            , benchParser "alex+happy" (mustStr dyckAlexHappy) dyck30k
            ]
        , bgroup
            ("sexp-" <> show (BS.length sexp256k) <> "B")
            [ benchParser "hasp-fused" (mustHasp sexpFused) sexp256k
            , benchParser "hasp-unfused" (mustHasp sexpUnfused) sexp256k
            , benchParser "flatparse" (mustStr sexpFlatparse) sexp256k
            , benchParser "attoparsec" (mustStr sexpAttoparsec) sexp256k
            , benchParser "megaparsec" (mustStr sexpMegaparsec) sexp256k
            , benchParser "parsec" (mustStr sexpParsec) sexp256k
            , benchParser "alex+happy" (mustStr sexpAlexHappy) sexp256k
            ]
        , bgroup
            ("json-" <> show (BS.length json80) <> "B")
            [ benchParser "hasp-fused" (mustHasp jsonFused) json80
            , benchParser "hasp-unfused" (mustHasp jsonUnfused) json80
            , benchParser "flatparse" (mustStr jsonFlatparse) json80
            , benchParser "attoparsec" (mustStr jsonAttoparsec) json80
            , benchParser "megaparsec" (mustStr jsonMegaparsec) json80
            , benchParser "parsec" (mustStr jsonParsec) json80
            , benchParser "alex+happy" (mustStr jsonAlexHappy) json80
            ]
        , bgroup
            ("ppm-" <> show (BS.length ppm160) <> "B")
            [ benchParser "hasp-fused" (mustHasp ppmFused) ppm160
            , benchParser "hasp-unfused" (mustHasp ppmUnfused) ppm160
            , benchParser "flatparse" (mustStr ppmFlatparse) ppm160
            , benchParser "attoparsec" (mustStr ppmAttoparsec) ppm160
            , benchParser "megaparsec" (mustStr ppmMegaparsec) ppm160
            , benchParser "parsec" (mustStr ppmParsec) ppm160
            , benchParser "alex+happy" (mustStr ppmAlexHappy) ppm160
            ]
        , bgroup
            ("csv-" <> show (BS.length csv4k) <> "B")
            [ benchParser "hasp-fused" (mustHasp csvFused) csv4k
            , benchParser "hasp-unfused" (mustHasp csvUnfused) csv4k
            , benchParser "flatparse" (mustStr csvFlatparse) csv4k
            , benchParser "attoparsec" (mustStr csvAttoparsec) csv4k
            , benchParser "megaparsec" (mustStr csvMegaparsec) csv4k
            , benchParser "parsec" (mustStr csvParsec) csv4k
            , benchParser "alex+happy" (mustStr csvAlexHappy) csv4k
            ]
        , bgroup
            ("arith-" <> show (BS.length arith256k) <> "B")
            [ benchParser "hasp-fused" (mustHasp arithFused) arith256k
            , benchParser "hasp-unfused" (mustHasp arithUnfused) arith256k
            , benchParser "flatparse" (mustStr arithFlatparse) arith256k
            , benchParser "attoparsec" (mustStr arithAttoparsec) arith256k
            , benchParser "megaparsec" (mustStr arithMegaparsec) arith256k
            , benchParser "parsec" (mustStr arithParsec) arith256k
            , benchParser "alex+happy" (mustStr arithAlexHappy) arith256k
            ]
        , bgroup
            ("pgn-" <> show (BS.length pgn250k) <> "B")
            [ benchParser "hasp-fused" (mustHasp pgnFused) pgn250k
            , benchParser "hasp-unfused" (mustHasp pgnUnfused) pgn250k
            , benchParser "flatparse" (mustStr pgnFlatparse) pgn250k
            , benchParser "attoparsec" (mustStr pgnAttoparsec) pgn250k
            , benchParser "megaparsec" (mustStr pgnMegaparsec) pgn250k
            , benchParser "parsec" (mustStr pgnParsec) pgn250k
            , benchParser "alex+happy" (mustStr pgnAlexHappy) pgn250k
            ]
        , bgroup
            ("http-" <> show (BS.length http1k) <> "B")
            [ benchParser "hasp-fused" (mustHasp httpFused) http1k
            , benchParser "hasp-unfused" (mustHasp httpUnfused) http1k
            , benchParser "flatparse" (mustStr httpFlatparse) http1k
            , benchParser "attoparsec" (mustStr httpAttoparsec) http1k
            , benchParser "megaparsec" (mustStr httpMegaparsec) http1k
            , benchParser "parsec" (mustStr httpParsec) http1k
            , benchParser "alex+happy" (mustStr httpAlexHappy) http1k
            ]
        , bgroup
            ("toml-" <> show (BS.length toml1k) <> "B")
            [ benchParser "hasp-fused" (mustHasp tomlFused) toml1k
            , benchParser "hasp-unfused" (mustHasp tomlUnfused) toml1k
            , benchParser "flatparse" (mustStr tomlFlatparse) toml1k
            , benchParser "attoparsec" (mustStr tomlAttoparsec) toml1k
            , benchParser "megaparsec" (mustStr tomlMegaparsec) toml1k
            , benchParser "parsec" (mustStr tomlParsec) toml1k
            , benchParser "alex+happy" (mustStr tomlAlexHappy) toml1k
            ]
        , bgroup
            ("prom-" <> show (BS.length prom500) <> "B")
            [ benchParser "hasp-fused" (mustHasp promFused) prom500
            , benchParser "hasp-unfused" (mustHasp promUnfused) prom500
            , benchParser "flatparse" (mustStr promFlatparse) prom500
            , benchParser "attoparsec" (mustStr promAttoparsec) prom500
            , benchParser "megaparsec" (mustStr promMegaparsec) prom500
            , benchParser "parsec" (mustStr promParsec) prom500
            , benchParser "alex+happy" (mustStr promAlexHappy) prom500
            ]
        ]
    , bgroup
        "scaling"
        [ bgroup
            "sexp-hasp-fused"
            [ bench "256KB" (nf (mustHasp sexpFused) sexp256k)
            , bench "512KB" (nf (mustHasp sexpFused) sexp512k)
            , bench "1MB" (nf (mustHasp sexpFused) sexp1m)
            , bench "2MB" (nf (mustHasp sexpFused) sexp2m)
            ]
        , bgroup
            "pgn-hasp-fused"
            [ bench "125KB" (nf (mustHasp pgnFused) pgn125k)
            , bench "250KB" (nf (mustHasp pgnFused) pgn250k)
            , bench "500KB" (nf (mustHasp pgnFused) pgn500k)
            , bench "1MB" (nf (mustHasp pgnFused) pgn1m)
            ]
        , bgroup
            "json-hasp-fused"
            [ bench "20-msgs" (nf (mustHasp jsonFused) json20)
            , bench "40-msgs" (nf (mustHasp jsonFused) json40)
            , bench "80-msgs" (nf (mustHasp jsonFused) json80)
            , bench "160-msgs" (nf (mustHasp jsonFused) json160)
            ]
        ]
    ]
