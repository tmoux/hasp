{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

module HaspCompiled (
  -- * Fused staged parsers (flap)
  dyckFused,
  sexpFused,
  jsonFused,
  ppmFused,
  csvFused,
  arithFused,
  pgnFused,

  -- * Unfused staged parsers (ablation baseline)
  dyckUnfused,
  sexpUnfused,
  jsonUnfused,
  ppmUnfused,
  csvUnfused,
  arithUnfused,
  pgnUnfused,

  -- * Compile-time IR & DFA state-count metrics (flap Table 1)
  BenchCompileStat (..),
  benchCompileStats,
) where

import Data.ByteString (ByteString)
import Grammars
import Hasp
import Hasp.Codegen.Fused (countFusedStates)
import Hasp.DGNF (normalize)
import Hasp.Fusion (FusedStats (..), fuse, fusedStats)
import Hasp.Hoas (toTerm)
import Hasp.Lexer (canonicalizeLexer)
import Hasp.Typecheck (runTC, typecheck)
import Language.Haskell.TH (unTypeCode, unsafeCodeCoerce)
import Language.Haskell.TH.Syntax (liftTyped)

dyckFused :: ByteString -> Either ParseError Int
dyckFused = $$(compileParser dyckLexer dyckGrammar)

sexpFused :: ByteString -> Either ParseError Int
sexpFused = $$(compileParser sexpLexer sexpGrammar)

jsonFused :: ByteString -> Either ParseError Int
jsonFused = $$(compileParser jsonLexer jsonGrammar)

ppmFused :: ByteString -> Either ParseError Bool
ppmFused = $$(compileParser ppmLexer ppmGrammar)

csvFused :: ByteString -> Either ParseError Int
csvFused = $$(compileParser csvLexer csvGrammar)

arithFused :: ByteString -> Either ParseError Int
arithFused = $$(compileParser arithLexer arithGrammar)

pgnFused :: ByteString -> Either ParseError PgnTally
pgnFused = $$(compileParser pgnLexer pgnGrammar)

dyckUnfused :: ByteString -> Either ParseError Int
dyckUnfused = $$(compileUnfused dyckLexer dyckGrammar)

sexpUnfused :: ByteString -> Either ParseError Int
sexpUnfused = $$(compileUnfused sexpLexer sexpGrammar)

jsonUnfused :: ByteString -> Either ParseError Int
jsonUnfused = $$(compileUnfused jsonLexer jsonGrammar)

ppmUnfused :: ByteString -> Either ParseError Bool
ppmUnfused = $$(compileUnfused ppmLexer ppmGrammar)

csvUnfused :: ByteString -> Either ParseError Int
csvUnfused = $$(compileUnfused csvLexer csvGrammar)

arithUnfused :: ByteString -> Either ParseError Int
arithUnfused = $$(compileUnfused arithLexer arithGrammar)

pgnUnfused :: ByteString -> Either ParseError PgnTally
pgnUnfused = $$(compileUnfused pgnLexer pgnGrammar)

data BenchCompileStat = BenchCompileStat
  { bcsName :: !String
  , bcsNTs :: !Int
  , bcsLoops :: !Int
  , bcsFusedProds :: !Int
  , bcsFusedStates :: !Int
  }
  deriving (Eq, Show)

benchCompileStats :: [BenchCompileStat]
benchCompileStats =
  $$( unsafeCodeCoerce $ do
        let measure name lexSpec gram = do
              let clex = either (error . show) id (canonicalizeLexer lexSpec)
                  typed = either (error . show) id (runTC (typecheck (toTerm gram)))
                  dgnf = normalize typed
                  fg = fuse clex dgnf
                  fs = fusedStats fg
              stCnt <- countFusedStates byteStringBackend fg
              pure (name, fs.fstatNTCount, fs.fstatLoopCount, fs.fstatProdCount, stCnt)
        rows <-
          sequence
            [ measure "dyck" dyckLexer dyckGrammar
            , measure "sexp" sexpLexer sexpGrammar
            , measure "json" jsonLexer jsonGrammar
            , measure "ppm" ppmLexer ppmGrammar
            , measure "csv" csvLexer csvGrammar
            , measure "arith" arithLexer arithGrammar
            , measure "pgn" pgnLexer pgnGrammar
            ]
        let mkRow (nm, nts, loops, prods, sts) =
              [||BenchCompileStat $$(liftTyped nm) $$(liftTyped nts) $$(liftTyped loops) $$(liftTyped prods) $$(liftTyped sts)||]
            listC = foldr (\x xs -> [||$$x : $$xs||]) [||[]||] (map mkRow rows)
        unTypeCode listC
    )
