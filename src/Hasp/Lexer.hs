module Hasp.Lexer (
  -- * Lexer AST & types
  LexAction (..),
  LexRule (..),
  Lexer (..),
  StagedLexer,
  UnstagedLexer,
  EnumLexer,
  UnstagedEnumLexer,
  CanonicalLexer (..),
  LexerError (..),
  prettyLexerError,
  actionNeedsSlice,
  actionTokenTag,

  -- * Surface Lexer DSL
  lexer,
  (==>),
  skip,
  emit,
  emitEnum,
  emitConstA,
  emitConst,
  emitConstU,
  emitSlice,
  emitWithA,
  emitWith,
  emitWithU,
  emitInt,

  -- * Canonicalization & unstaged reference interpreter
  canonicalizeLexer,
  lexUnstaged,
  lexCanonical,
  parseAsciiInt,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Hasp.Action (StagedAct, stagedConstRaw, stagedFnRaw)
import Hasp.Error (ErrorItem (..), ParseError, makeParseError)
import Hasp.Regex (Regex (..), deriv, nullable, rAlt, rAlts, rAnd, rBot, rNot)
import Hasp.Stream (Token (..))
import Hasp.Token (Some, UnitTok (..), mkSome)
import Language.Haskell.TH (Code, Q)

{- | Action executed when a lexer rule matches a token slice.
Parameterized by action representation @arr@ ('StagedAct' or '(->)'),
slice type @s@ (e.g. 'ByteString' or 'Data.Text.Text'), and token GADT @tok@.
-}
data LexAction arr s tok where
  LexSkip :: LexAction arr s tok
  LexEmitUnit :: tok () -> LexAction arr s tok
  LexEmitConst :: tok a -> arr () a -> LexAction arr s tok
  LexEmitSlice :: tok s -> LexAction arr s tok
  LexEmitWith :: tok a -> arr s a -> LexAction arr s tok
  LexEmitInt :: tok Int -> LexAction arr s tok

-- | Returns 'True' if this action inspects the matched byte slice.
actionNeedsSlice :: LexAction arr s tok -> Bool
actionNeedsSlice = \case
  LexSkip -> False
  LexEmitUnit _ -> False
  LexEmitConst _ _ -> False
  LexEmitSlice _ -> True
  LexEmitWith _ _ -> True
  LexEmitInt _ -> True

actionTokenTag :: LexAction arr s tok -> Maybe (Some tok)
actionTokenTag = \case
  LexSkip -> Nothing
  LexEmitUnit t -> Just (mkSome t)
  LexEmitConst t _ -> Just (mkSome t)
  LexEmitSlice t -> Just (mkSome t)
  LexEmitWith t _ -> Just (mkSome t)
  LexEmitInt t -> Just (mkSome t)

data LexRule arr s tok = LexRule
  { ruleRegex :: !Regex
  , ruleAction :: !(LexAction arr s tok)
  }

newtype Lexer arr s tok = Lexer
  { lexerRules :: [LexRule arr s tok]
  }

type StagedLexer s tok = Lexer StagedAct s tok

type UnstagedLexer s tok = Lexer (->) s tok

-- | Staged lexer whose tokens are a plain Haskell enum/ADT (no GADT required).
type EnumLexer s t = StagedLexer s (UnitTok t)

-- | Unstaged lexer whose tokens are a plain Haskell enum/ADT (no GADT required).
type UnstagedEnumLexer s t = UnstagedLexer s (UnitTok t)

{- | Canonicalized lexer (@flap@ §4):
  * Every rule regex is non-nullable.
  * 'canonSkip' and all rules in 'canonTokenRules' are pairwise disjoint on the left.
  * All @Skip@ rules have been merged into 'canonSkip' (which may be 'RBot').
-}
data CanonicalLexer arr s tok = CanonicalLexer
  { canonSkip :: !Regex
  , canonTokenRules :: ![LexRule arr s tok]
  }

data LexerError
  = EmptyLexer
  | NullableRule !Int !Regex
  deriving (Show, Eq)

prettyLexerError :: LexerError -> String
prettyLexerError = \case
  EmptyLexer -> "Lexer has no rules"
  NullableRule idx r ->
    "Lexer rule #"
      <> show idx
      <> " is nullable (matches the empty string, which would loop infinitely): "
      <> show r

-- ---------------------------------------------------------------------------
-- Surface Lexer DSL
-- ---------------------------------------------------------------------------

lexer :: [LexRule arr s tok] -> Lexer arr s tok
lexer = Lexer

(==>) :: Regex -> LexAction arr s tok -> LexRule arr s tok
(==>) = LexRule

infix 4 ==>

skip :: LexAction arr s tok
skip = LexSkip

emit :: tok () -> LexAction arr s tok
emit = LexEmitUnit

-- | Emit a plain (non-GADT) unit-valued token in a lexer rule.
emitEnum :: t -> LexAction arr s (UnitTok t)
emitEnum = LexEmitUnit . UnitTok

emitConstA :: tok a -> arr () a -> LexAction arr s tok
emitConstA = LexEmitConst

emitConst :: tok a -> Code Q a -> LexAction StagedAct s tok
emitConst t c = LexEmitConst t (stagedConstRaw c)

emitConstU :: tok a -> a -> LexAction (->) s tok
emitConstU t x = LexEmitConst t (const x)

emitSlice :: tok s -> LexAction arr s tok
emitSlice = LexEmitSlice

emitWithA :: tok a -> arr s a -> LexAction arr s tok
emitWithA = LexEmitWith

emitWith :: tok a -> Code Q (s -> a) -> LexAction StagedAct s tok
emitWith t f = LexEmitWith t (stagedFnRaw f)

emitWithU :: tok a -> (s -> a) -> LexAction (->) s tok
emitWithU = LexEmitWith

emitInt :: tok Int -> LexAction arr s tok
emitInt = LexEmitInt

-- ---------------------------------------------------------------------------
-- Canonicalization (flap §4)
-- ---------------------------------------------------------------------------

{- | Validate and canonicalize a prioritized lexer:
  1. Reject empty lexers or rules matching the empty string @ε@.
  2. Enforce first-rule priority by intersecting each rule @r_i@ with
     @¬(r_1 | ... | r_{i-1})@, making all rules pairwise disjoint.
  3. Merge all @Skip@ rules into a single 'canonSkip' regex.
-}
canonicalizeLexer :: Lexer arr s tok -> Either LexerError (CanonicalLexer arr s tok)
canonicalizeLexer (Lexer []) = Left EmptyLexer
canonicalizeLexer (Lexer rules) = do
  checkNonNullable 0 rules
  let disjoint = makeDisjoint rBot rules
      (skips, toks) = partitionSkips disjoint
  Right
    CanonicalLexer
      { canonSkip = rAlts skips
      , canonTokenRules = toks
      }
 where
  checkNonNullable _ [] = Right ()
  checkNonNullable !idx (LexRule r _ : rs)
    | nullable r = Left (NullableRule idx r)
    | otherwise = checkNonNullable (idx + 1) rs

  makeDisjoint _ [] = []
  makeDisjoint seen (LexRule r act : rs) =
    let !r' = rAnd r (rNot seen)
        !seen' = rAlt seen r
     in case r' of
          RBot -> makeDisjoint seen' rs
          _ -> LexRule r' act : makeDisjoint seen' rs

  partitionSkips [] = ([], [])
  partitionSkips (rule@(LexRule r act) : rs) =
    let (skips, toks) = partitionSkips rs
     in case act of
          LexSkip -> (r : skips, toks)
          _ -> (skips, rule : toks)

-- ---------------------------------------------------------------------------
-- Unstaged longest-match derivative lexer (flap Fig. 7)
-- ---------------------------------------------------------------------------

-- | Parse a signed/unsigned ASCII base-10 integer directly from a 'ByteString'.
parseAsciiInt :: ByteString -> Int
parseAsciiInt bs
  | BS.null bs = 0
  | otherwise = case BS.index bs 0 of
      0x2D -> negate (go 1 0) -- '-'
      0x2B -> go 1 0 -- '+'
      _ -> go 0 0
 where
  !n = BS.length bs
  go !i !acc
    | i >= n = acc
    | otherwise =
        let !b = BS.index bs i
            !d = fromIntegral (b - 0x30) :: Int
         in go (i + 1) (acc * 10 + d)

evalAction :: LexAction (->) ByteString tok -> ByteString -> Maybe (Some (Token tok))
evalAction act slice = case act of
  LexSkip -> Nothing
  LexEmitUnit t -> Just (mkSome (Token t ()))
  LexEmitConst t f -> Just (mkSome (Token t (f ())))
  LexEmitSlice t -> Just (mkSome (Token t slice))
  LexEmitWith t f -> Just (mkSome (Token t (f slice)))
  LexEmitInt t -> Just (mkSome (Token t (parseAsciiInt slice)))

-- | Run an unstaged prioritized lexer on a 'ByteString' using longest-match,
-- first-rule-wins semantics (reference implementation for differential testing).
lexUnstaged ::
  Lexer (->) ByteString tok ->
  ByteString ->
  Either ParseError [Some (Token tok)]
lexUnstaged (Lexer rules) bs = lexLoop rules bs 0

-- | Run a canonicalized unstaged lexer on a 'ByteString'.
lexCanonical ::
  CanonicalLexer (->) ByteString tok ->
  ByteString ->
  Either ParseError [Some (Token tok)]
lexCanonical CanonicalLexer{canonSkip, canonTokenRules} bs =
  let allRules =
        [LexRule canonSkip LexSkip | canonSkip /= RBot] <> canonTokenRules
   in lexLoop allRules bs 0

lexLoop ::
  forall tok.
  [LexRule (->) ByteString tok] ->
  ByteString ->
  Int ->
  Either ParseError [Some (Token tok)]
lexLoop initRules bs !start
  | start >= BS.length bs = Right []
  | otherwise = scan initRules Nothing start
 where
  !len = BS.length bs

  scan ::
    [LexRule (->) ByteString tok] ->
    Maybe (LexAction (->) ByteString tok, Int) ->
    Int ->
    Either ParseError [Some (Token tok)]
  scan active best !i
    | i >= len = finish best
    | otherwise =
        let !b = BS.index bs i
            active' =
              [ LexRule r' act
              | LexRule r act <- active
              , let !r' = deriv b r
              , r' /= RBot
              ]
         in if null active'
              then finish best
              else
                let best' = case firstAccepting active' of
                      Just act -> Just (act, i + 1)
                      Nothing -> best
                 in scan active' best' (i + 1)

  firstAccepting :: [LexRule (->) ByteString tok] -> Maybe (LexAction (->) ByteString tok)
  firstAccepting [] = Nothing
  firstAccepting (LexRule r act : rs)
    | nullable r = Just act
    | otherwise = firstAccepting rs

  finish :: Maybe (LexAction (->) ByteString tok, Int) -> Either ParseError [Some (Token tok)]
  finish Nothing =
    let unexp =
          if start >= len
            then Just EndOfInput
            else Just (UnexpectedByte (BS.index bs start))
     in Left (makeParseError "" bs start unexp [])
  finish (Just (act, endPos)) =
    let slice = BS.take (endPos - start) (BS.drop start bs)
     in case evalAction act slice of
          Nothing -> lexLoop initRules bs endPos
          Just tokVal -> (tokVal :) <$> lexLoop initRules bs endPos
