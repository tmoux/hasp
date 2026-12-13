{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Hasp.TH (
  -- * Compile-time validation witnesses
  Checked,
  checkParser,
  checkLexer,

  -- * Staged fused parser compilation (flap)
  compileParser,
  compileParserWith,
  compileParserWithName,
  compileParserPrefix,
  compileParserPrefixWith,

  -- * Staged unfused parser compilation (ablation baseline)
  compileUnfused,
  compileUnfusedWith,
) where

import Control.Monad.Except (runExcept)
import Hasp.Action (StagedAct)
import Hasp.Backend (HasInputBackend (..), InputBackend)
import Hasp.Codegen.Fused (
  generateFusedParserWithName,
  generateFusedPrefixParserWithName,
 )
import Hasp.Codegen.Unfused (generateUnfusedParser)
import Hasp.DGNF (DGNF, normalize, validateDGNF)
import Hasp.Error (ParseError)
import Hasp.Fusion (fuse)
import Hasp.Hoas (Hoas, StagedGrammar, toTerm)
import Hasp.Lexer (CanonicalLexer, Lexer, StagedLexer, canonicalizeLexer, prettyLexerError)
import Hasp.Token (GCompare, GShow)
import Hasp.Typecheck (prettyTypeError, typecheck)
import Language.Haskell.TH (Code (..), Q)

-- | Witness that a grammar or lexer passed static validation at compile time.
data Checked a = Checked

checkParser ::
  forall arr t a.
  (GShow t, GCompare t) =>
  Hoas arr t a ->
  Code Q (Checked (Hoas arr t a))
checkParser p = case runExcept $ (typecheck . toTerm) p of
  Left err -> Code $ fail (prettyTypeError err)
  Right _ -> [||Checked||]

checkLexer ::
  forall arr s t.
  Lexer arr s t ->
  Code Q (Checked (Lexer arr s t))
checkLexer l = case canonicalizeLexer l of
  Left err -> Code $ fail (prettyLexerError err)
  Right _ -> [||Checked||]

prepare ::
  (GShow t, GCompare t) =>
  StagedLexer s t ->
  StagedGrammar t a ->
  Either String (CanonicalLexer StagedAct s t, DGNF StagedAct t a)
prepare rawLex g = do
  canon <- either (Left . prettyLexerError) Right (canonicalizeLexer rawLex)
  typed <- either (Left . prettyTypeError) Right (runExcept (typecheck (toTerm g)))
  let dgnf = normalize typed
  case validateDGNF dgnf of
    [] -> Right (canon, dgnf)
    vs -> Left ("Internal DGNF invariant violation: " <> show vs)

-- | Compile a lexer and grammar into a zero-allocation, token-free fused full-input
-- parser for any 'HasInputBackend' input type (@ByteString@, @Text@, @ShortByteString@, @String@).
compileParser ::
  (HasInputBackend s, GShow t, GCompare t) =>
  StagedLexer s t ->
  StagedGrammar t a ->
  Code Q (s -> Either ParseError a)
compileParser = compileParserWith inputBackend

compileParserWith ::
  (GShow t, GCompare t) =>
  InputBackend s ->
  StagedLexer s t ->
  StagedGrammar t a ->
  Code Q (s -> Either ParseError a)
compileParserWith backend = compileParserWithName backend "<input>"

compileParserWithName ::
  (GShow t, GCompare t) =>
  InputBackend s ->
  String ->
  StagedLexer s t ->
  StagedGrammar t a ->
  Code Q (s -> Either ParseError a)
compileParserWithName backend srcName rawLex g =
  case prepare rawLex g of
    Left err -> Code $ fail err
    Right (canon, dgnf) ->
      generateFusedParserWithName backend srcName (fuse canon dgnf)

-- | Compile a lexer and grammar into a fused prefix parser returning @(result, remainingInput)@.
compileParserPrefix ::
  (HasInputBackend s, GShow t, GCompare t) =>
  StagedLexer s t ->
  StagedGrammar t a ->
  Code Q (s -> Either ParseError (a, s))
compileParserPrefix = compileParserPrefixWith inputBackend

compileParserPrefixWith ::
  (GShow t, GCompare t) =>
  InputBackend s ->
  StagedLexer s t ->
  StagedGrammar t a ->
  Code Q (s -> Either ParseError (a, s))
compileParserPrefixWith backend rawLex g =
  case prepare rawLex g of
    Left err -> Code $ fail err
    Right (canon, dgnf) ->
      generateFusedPrefixParserWithName backend "<input>" (fuse canon dgnf)

-- | Compile a lexer and grammar into a staged but **unfused** parser (for ablation
-- benchmarks comparing staging alone vs. lexer-parser fusion).
compileUnfused ::
  (HasInputBackend s, GShow t, GCompare t) =>
  StagedLexer s t ->
  StagedGrammar t a ->
  Code Q (s -> Either ParseError a)
compileUnfused = compileUnfusedWith inputBackend

compileUnfusedWith ::
  (GShow t, GCompare t) =>
  InputBackend s ->
  StagedLexer s t ->
  StagedGrammar t a ->
  Code Q (s -> Either ParseError a)
compileUnfusedWith backend rawLex g =
  case prepare rawLex g of
    Left err -> Code $ fail err
    Right (canon, dgnf) ->
      generateUnfusedParser backend "<input>" canon dgnf
