{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

{- | Interactive @hasp@ playground & CLI.

Load directly in GHCi via @cabal repl exe:hasp@ to experiment with the compiled
example parsers and inspection helpers, or run from the command line:

@
cabal run hasp                                -- showcase + REPL cheat sheet
cabal run hasp -- arith "1 + 2 * (3 + 4)"     -- parse a single input
cabal run hasp -- json '{"a": [1, true]}'     -- parse JSON into an AST
cabal run hasp -- sexp "(define (sq x) (* x x))"
cabal run hasp -- arith                       -- interactive line-by-line prompt
@
-}
module Main (
  -- * Compiled fused parsers (Stage 2 splices)
  parseDyck,
  parseSexp,
  parseArith,
  parseArithText,
  parseJson,
  parseCsv,

  -- * REPL helper functions
  parseTest,
  parseTestText,
  parseFile,
  evalUnstaged,
  inspectGrammar,
  showGenerated,

  -- * Re-exports for interactive experimentation in GHCi
  module ExampleGrammars,
  module Hasp,

  -- * CLI entry point
  main,
) where

import Control.Monad (when)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.List (intercalate)
import qualified Data.Set as S
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import ExampleGrammars
import Hasp
import Hasp.Codegen.Fused (countFusedStates)
import Hasp.DGNF (DGNFStats (..), dgnfStats, normalize)
import Hasp.Fusion (FusedStats (..), fuse, fusedStats, interpFusedFull)
import Hasp.Hoas (UnstagedGrammar, toTerm)
import Hasp.Lexer (Lexer, StagedLexer, canonicalizeLexer, prettyLexerError)
import Hasp.Token (showToken)
import Hasp.Typecheck (runTC, typecheck)
import Hasp.Types (Tp (..))
import Language.Haskell.TH (pprint, runQ, unTypeCode)
import System.Environment (getArgs)
import System.IO (hFlush, isEOF, stdout)

-- ---------------------------------------------------------------------------
-- Compiled fused parsers (zero-allocation TH splices)
-- ---------------------------------------------------------------------------

-- | Count balanced parenthesis pairs.
parseDyck :: ByteString -> Either ParseError Int
parseDyck = $$(compileParser dyckLexer dyckGrammar)

-- | Parse an S-expression into a 'Sexp' AST.
parseSexp :: ByteString -> Either ParseError Sexp
parseSexp = $$(compileParser sexpLexer sexpGrammar)

-- | Parse and evaluate an arithmetic expression over 'ByteString'.
parseArith :: ByteString -> Either ParseError Int
parseArith = $$(compileParser arithLexer arithGrammar)

-- | Parse and evaluate an arithmetic expression directly over zero-copy 'Text'.
parseArithText :: Text -> Either ParseError Int
parseArithText = $$(compileParser arithTextLexer arithGrammar)

-- | Parse a JSON document into a 'JsonVal' AST.
parseJson :: ByteString -> Either ParseError JsonVal
parseJson = $$(compileParser jsonLexer jsonGrammar)

-- | Parse an RFC 4180 CSV document into rows of field slices.
parseCsv :: ByteString -> Either ParseError [[ByteString]]
parseCsv = $$(compileParser csvLexer csvGrammar)

-- ---------------------------------------------------------------------------
-- REPL helper functions
-- ---------------------------------------------------------------------------

-- | Run a 'ByteString' parser on a 'String' input and pretty-print the result or error.
--
-- >>> parseTest parseArith "1 + 2 * (3 + 4)"
-- Right 15
parseTest :: (Show a) => (ByteString -> Either ParseError a) -> String -> IO ()
parseTest p s = do
  let bs = TE.encodeUtf8 (T.pack s)
  case p bs of
    Right val -> print val
    Left err -> putStr (prettyParseError bs err)

-- | Run a zero-copy 'Text' parser on a 'String' input and pretty-print the result or error.
--
-- >>> parseTestText parseArithText "10 * (2 + 3)"
-- 50
parseTestText :: (Show a) => (Text -> Either ParseError a) -> String -> IO ()
parseTestText p s = do
  let txt = T.pack s
  case p txt of
    Right val -> print val
    Left err -> putStr (prettyParseError (TE.encodeUtf8 txt) err)

-- | Parse a file from disk with a 'ByteString' parser and print the result or error.
parseFile :: (Show a) => (ByteString -> Either ParseError a) -> FilePath -> IO ()
parseFile p path = do
  bs <- BS.readFile path
  case p bs of
    Right val -> print val
    Left err -> putStr (prettyParseError bs err)

-- | Typecheck, normalize, fuse, and interpret an ad-hoc unstaged grammar directly
-- in GHCi without needing a separate Template Haskell splice module.
evalUnstaged ::
  (GShow t, GCompare t, Show a) =>
  Lexer (->) ByteString t ->
  UnstagedGrammar t a ->
  String ->
  IO ()
evalUnstaged rawLex gram s =
  case canonicalizeLexer rawLex of
    Left lexErr -> putStrLn (prettyLexerError lexErr)
    Right clex ->
      case runTC (typecheck (toTerm gram)) of
        Left tcErr -> putStrLn (prettyTypeError tcErr)
        Right typed -> do
          let dgnf = normalize typed
              fg = fuse clex dgnf
              bs = TE.encodeUtf8 (T.pack s)
          case interpFusedFull fg bs of
            Right val -> print val
            Left err -> putStr (prettyParseError bs err)

-- | Inspect static grammar types, DGNF stats, fusion stats, and generated DFA state count.
--
-- >>> inspectGrammar arithLexer arithGrammar
inspectGrammar ::
  (GShow t, GCompare t) =>
  StagedLexer ByteString t ->
  StagedGrammar t a ->
  IO ()
inspectGrammar rawLex gram =
  case canonicalizeLexer rawLex of
    Left lexErr -> putStrLn ("Lexer error:\n" <> prettyLexerError lexErr)
    Right clex ->
      case runTC (typecheck (toTerm gram)) of
        Left tcErr -> putStrLn ("Typecheck error:\n" <> prettyTypeError tcErr)
        Right typed -> do
          let tp = snd typed
              dgnf = normalize typed
              fg = fuse clex dgnf
              ds = dgnfStats dgnf
              fs = fusedStats fg
          states <- runQ (countFusedStates byteStringBackend fg)
          putStrLn $ "Typecheck:    OK"
          putStrLn $ "  nullable:   " <> show tp.null
          putStrLn $ "  guarded:    " <> show tp.guarded
          putStrLn $ "  First:      {" <> intercalate ", " (map showToken (S.toList tp.first)) <> "}"
          putStrLn $ "  FLast:      {" <> intercalate ", " (map showToken (S.toList tp.flast)) <> "}"
          putStrLn $ "DGNF IR:      " <> show ds.statNTCount <> " NTs, " <> show ds.statLoopCount <> " loops, " <> show ds.statProdCount <> " prods"
          putStrLn $ "Fused IR:     " <> show fs.fstatNTCount <> " NTs, " <> show fs.fstatLoopCount <> " loops, " <> show fs.fstatProdCount <> " prods (" <> show fs.fstatPrefixConflictNTs <> " prefix-conflict NTs)"
          putStrLn $ "DFA codegen:  " <> show states <> " states"

-- | Pretty-print the Template Haskell code generated by 'compileParser' for a grammar.
--
-- >>> showGenerated dyckLexer dyckGrammar
showGenerated ::
  (GShow t, GCompare t) =>
  StagedLexer ByteString t ->
  StagedGrammar t a ->
  IO ()
showGenerated rawLex gram = do
  expr <- runQ (unTypeCode (compileParser rawLex gram))
  putStrLn (pprint expr)

-- ---------------------------------------------------------------------------
-- CLI & interactive mini-REPL
-- ---------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> runShowcase
    ["--help"] -> printUsage
    ["-h"] -> printUsage
    [name] -> runInteractive name
    (name : rest) -> runOnce name (unwords rest)

printUsage :: IO ()
printUsage =
  putStr $
    unlines
      [ "hasp — typed algebraic parser combinators with fused lexing"
      , ""
      , "Usage:"
      , "  cabal run hasp                         Run demo showcase & print REPL guide"
      , "  cabal run hasp -- <parser> <input>     Parse a single input string"
      , "  cabal run hasp -- <parser>             Start an interactive prompt for <parser>"
      , ""
      , "Available parsers: dyck, sexp, arith, arith-text, json, csv"
      , ""
      , "GHCi playground:"
      , "  cabal repl exe:hasp"
      , "  > parseTest parseArith \"1 + 2 * (3 + 4)\""
      , "  > parseTest parseJson \"{\\\"ok\\\": [1, true, null]}\""
      , "  > parseTest parseSexp \"(define (sq x) (* x x))\""
      , "  > inspectGrammar jsonLexer jsonGrammar"
      , "  > showGenerated dyckLexer dyckGrammar"
      ]

runOnce :: String -> String -> IO ()
runOnce name input = case lookupParser name of
  Just runP -> runP input
  Nothing -> do
    putStrLn $ "Unknown parser: " <> name
    putStrLn "Available parsers: dyck, sexp, arith, arith-text, json, csv"

runInteractive :: String -> IO ()
runInteractive name = case lookupParser name of
  Nothing -> do
    putStrLn $ "Unknown parser: " <> name
    putStrLn "Available parsers: dyck, sexp, arith, arith-text, json, csv"
  Just runP -> do
    putStrLn $ "Interactive " <> name <> " parser (Ctrl-D or :q to quit):"
    loop runP
 where
  loop runP = do
    putStr (name <> "> ")
    hFlush stdout
    eof <- isEOF
    when (not eof) $ do
      line <- getLine
      when (line /= ":q" && line /= ":quit") $ do
        let inp = if name == "csv" then line <> "\n" else line
        runP inp
        loop runP

lookupParser :: String -> Maybe (String -> IO ())
lookupParser = \case
  "dyck" -> Just (parseTest parseDyck)
  "sexp" -> Just (parseTest parseSexp)
  "arith" -> Just (parseTest parseArith)
  "arith-text" -> Just (parseTestText parseArithText)
  "json" -> Just (parseTest parseJson)
  "csv" -> Just (parseTest parseCsv)
  _ -> Nothing

runShowcase :: IO ()
runShowcase = do
  putStrLn "=== hasp interactive playground ==="
  putStrLn ""
  demo "arith" parseArith "1 + 2 * (3 + 4)"
  demo "sexp" parseSexp "(define (square x) (* x x))"
  demo "json" parseJson "{\"lang\": \"hasp\", \"linear\": true, \"phases\": [1, 2, 3]}"
  demo "dyck" parseDyck "(()(()))"
  demo "csv" parseCsv "name,score\n\"Ada, Lovelace\",100\nGrace,99\n"
  putStrLn "--- Error diagnostic example (arith on \"1 + 2 * ()\") ---"
  parseTest parseArith "1 + 2 * ()"
  putStrLn "--- Grammar inspection (arith) ---"
  inspectGrammar arithLexer arithGrammar
  putStrLn ""
  putStrLn "Try in GHCi (`cabal repl exe:hasp`):"
  putStrLn "  parseTest parseJson \"{\\\"a\\\": [1, 2, 3]}\""
  putStrLn "  parseTestText parseArithText \"10 * (2 + 3)\""
  putStrLn "  inspectGrammar jsonLexer jsonGrammar"
  putStrLn "  showGenerated dyckLexer dyckGrammar"
  putStrLn "Or run an interactive prompt: cabal run hasp -- arith"
 where
  demo :: (Show a) => String -> (ByteString -> Either ParseError a) -> String -> IO ()
  demo labelName p sample = do
    putStrLn $ "[" <> labelName <> "] " <> show sample
    putStr "  => "
    parseTest p sample
    putStrLn ""
