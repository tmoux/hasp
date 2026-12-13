{- | Top-level public interface for @hasp@: typed algebraic parser combinators
with linear-time guarantees and fused lexer-parser Template Haskell compilation.

Import @Hasp@ for the staged grammar DSL, @Hasp.Regex@ (qualified) for lexer
regular expressions, and @Hasp.Lexer@ for defining prioritized lexers.
-}
module Hasp (
  -- * Staged Grammar DSL
  StagedGrammar,
  EnumGrammar,
  EnumLexer,
  Hoas,
  eps,
  epsL,
  tok,
  enumTok,
  bot,
  seq,
  (>>>),
  alt,
  (<|>),
  mapC,
  (<$$>),
  (<@@>),
  (==>),
  ($>>),
  (<$$),
  (*>>),
  (<<*),
  map2,
  map3,
  fix,
  fix2,
  fix3,
  share,
  label,
  (<?>),
  manyFoldL,
  someFoldL,
  sepBy1FoldL,
  sepByFoldL,

  -- * Derived Combinators
  option,
  between,
  star,
  many,
  some,
  many1,
  sepBy1,
  sepBy,
  charset,
  choice,
  count,
  skipMany,
  skipSome,
  countMany,
  chainr1,
  chainrC,
  chainl1,
  chainlC,

  -- * Token Tags (Plain Enum & GADT Derivation)
  UnitTok (..),
  deriveToken,
  GShow (..),
  GEq (..),
  GCompare (..),
  GOrdering (..),

  -- * Input Backends
  InputBackend,
  HasInputBackend (..),
  byteStringBackend,
  textBackend,
  shortByteStringBackend,
  stringBackend,

  -- * Template Haskell Compilation & Static Checks
  Checked,
  checkParser,
  checkLexer,
  compileParser,
  compileParserWith,
  compileParserWithName,
  compileParserPrefix,
  compileParserPrefixWith,
  compileUnfused,
  compileUnfusedWith,

  -- * Error Reporting
  ParseError (..),
  SourcePos (..),
  ErrorItem (..),
  prettyParseError,
  TypeError (..),
  prettyTypeError,
) where

import Hasp.Backend
import Hasp.Combinators
import Hasp.Error
import Hasp.Hoas
import Hasp.Lexer (EnumLexer)
import Hasp.TH
import Hasp.Token
import Hasp.Typecheck (TypeError (..), prettyTypeError)
import Prelude hiding (seq)
