module Hasp.Regex (
  -- * Extended regular expression AST
  Regex (..),

  -- * Smart constructors (Brzozowski ACI-normalized)
  rBot,
  rEps,
  rTop,
  rByte,
  rSet,
  rSeq,
  rAlt,
  rAlts,
  rAnd,
  rAnds,
  rStar,
  rNot,
  rDiff,
  rPlus,
  rOpt,
  rRep,

  -- * Surface combinators & UTF-8 helpers
  (<|>),
  (.&.),
  complement,
  diff,
  star,
  plus,
  opt,
  rep,
  anyByte,
  anyChar,
  char,
  string,
  charRange,
  oneOf,
  noneOf,
  notByte,
  notChar,
  digit,
  lower,
  upper,
  alpha,
  alphaNum,
  hexDigit,
  space,

  -- * Derivative operations & matching
  nullable,
  deriv,
  derivBytes,
  matches,
  collectLeadSets,
  charClasses,
  charClassesMany,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import Data.Char (chr, ord)
import qualified Data.Set as S
import Data.String (IsString (..))
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Hasp.Regex.ByteSet (ByteSet)
import qualified Hasp.Regex.ByteSet as BSet

{- | Extended Brzozowski regular expressions over 'Word8'.
Smart constructors enforce Brzozowski's ACI (associativity, commutativity,
idempotence) laws plus @⊥@/@ε@/@⊤@ identities so the derivative state space
is guaranteed finite.
-}
data Regex
  = RBot
  | REps
  | RSet !ByteSet
  | RSeq !Regex !Regex
  | -- | Sorted, deduplicated list of @>= 2@ non-empty branches with at most one 'RSet'.
    RAlt ![Regex]
  | -- | Sorted, deduplicated list of @>= 2@ non-top branches with at most one 'RSet'.
    RAnd ![Regex]
  | RStar !Regex
  | RNot !Regex
  deriving (Eq, Ord, Show)

instance Semigroup Regex where
  (<>) = rSeq

instance Monoid Regex where
  mempty = REps

instance IsString Regex where
  fromString = string

-- ---------------------------------------------------------------------------
-- Smart constructors (ACI-normalized)
-- ---------------------------------------------------------------------------

rBot :: Regex
rBot = RBot

rEps :: Regex
rEps = REps

-- | Universal language @Σ* = ¬⊥@.
rTop :: Regex
rTop = RNot RBot

rByte :: Word8 -> Regex
rByte = RSet . BSet.singleton

rSet :: ByteSet -> Regex
rSet bs
  | BSet.isEmpty bs = RBot
  | otherwise = RSet bs

-- | Right-associated concatenation with @⊥@ and @ε@ identities.
rSeq :: Regex -> Regex -> Regex
rSeq RBot _ = RBot
rSeq _ RBot = RBot
rSeq REps r = r
rSeq r REps = r
rSeq (RSeq r1 r2) r3 = rSeq r1 (rSeq r2 r3)
rSeq r1 r2 = RSeq r1 r2

rAlt :: Regex -> Regex -> Regex
rAlt a b = rAlts [a, b]

-- | ACI-normalized n-ary union: flattens nested 'RAlt', merges 'RSet's,
-- drops 'RBot', short-circuits on 'rTop', and sorts/deduplicates.
rAlts :: [Regex] -> Regex
rAlts xs =
  case flattenAlt xs BSet.empty S.empty of
    Nothing -> rTop
    Just (bset, others) ->
      let merged =
            if BSet.isEmpty bset
              then S.toAscList others
              else S.toAscList (S.insert (RSet bset) others)
       in case merged of
            [] -> RBot
            [r] -> r
            rs -> RAlt rs
 where
  flattenAlt :: [Regex] -> ByteSet -> S.Set Regex -> Maybe (ByteSet, S.Set Regex)
  flattenAlt [] bset acc = Just (bset, acc)
  flattenAlt (r : rs) bset acc = case r of
    RBot -> flattenAlt rs bset acc
    RNot RBot -> Nothing
    RSet bs -> flattenAlt rs (BSet.union bset bs) acc
    RAlt sub -> flattenAlt (sub <> rs) bset acc
    other -> flattenAlt rs bset (S.insert other acc)

rAnd :: Regex -> Regex -> Regex
rAnd a b = rAnds [a, b]

-- | ACI-normalized n-ary intersection: flattens nested 'RAnd', intersects 'RSet's,
-- drops 'rTop', short-circuits on 'RBot', and sorts/deduplicates.
rAnds :: [Regex] -> Regex
rAnds xs =
  case flattenAnd xs Nothing S.empty of
    Nothing -> RBot
    Just (mBset, others) ->
      let merged = case mBset of
            Nothing -> S.toAscList others
            Just bs ->
              if BSet.isEmpty bs
                then []
                else S.toAscList (S.insert (RSet bs) others)
       in case (mBset, merged) of
            (Just bs, _) | BSet.isEmpty bs -> RBot
            (_, []) -> rTop
            (_, [r]) -> r
            (_, rs) -> RAnd rs
 where
  flattenAnd :: [Regex] -> Maybe ByteSet -> S.Set Regex -> Maybe (Maybe ByteSet, S.Set Regex)
  flattenAnd [] mBset acc = Just (mBset, acc)
  flattenAnd (r : rs) mBset acc = case r of
    RBot -> Nothing
    RNot RBot -> flattenAnd rs mBset acc
    RSet bs ->
      let bs' = maybe bs (BSet.intersection bs) mBset
       in if BSet.isEmpty bs'
            then Nothing
            else flattenAnd rs (Just bs') acc
    RAnd sub -> flattenAnd (sub <> rs) mBset acc
    other -> flattenAnd rs mBset (S.insert other acc)

rStar :: Regex -> Regex
rStar RBot = REps
rStar REps = REps
rStar (RStar r) = RStar r
rStar (RNot RBot) = rTop
rStar r = RStar r

rNot :: Regex -> Regex
rNot (RNot r) = r
rNot r = RNot r

rDiff :: Regex -> Regex -> Regex
rDiff r s = rAnd r (rNot s)

rPlus :: Regex -> Regex
rPlus r = rSeq r (rStar r)

rOpt :: Regex -> Regex
rOpt r = rAlt r REps

rRep :: Int -> Regex -> Regex
rRep n r
  | n <= 0 = REps
  | otherwise = foldr rSeq REps (replicate n r)

-- ---------------------------------------------------------------------------
-- Surface combinators & UTF-8 constructors
-- ---------------------------------------------------------------------------

(<|>) :: Regex -> Regex -> Regex
(<|>) = rAlt

infixl 3 <|>

(.&.) :: Regex -> Regex -> Regex
(.&.) = rAnd

infixl 4 .&.

complement :: Regex -> Regex
complement = rNot

diff :: Regex -> Regex -> Regex
diff = rDiff

star :: Regex -> Regex
star = rStar

plus :: Regex -> Regex
plus = rPlus

opt :: Regex -> Regex
opt = rOpt

rep :: Int -> Regex -> Regex
rep = rRep

anyByte :: Regex
anyByte = RSet BSet.full

-- | Matches any single valid Unicode scalar value encoded in UTF-8.
anyChar :: Regex
anyChar = charRange '\x0000' '\x10FFFF'

-- | Matches a single Unicode character encoded in UTF-8.
char :: Char -> Regex
char c = encodeUtf8Bytes (TE.encodeUtf8 (T.singleton c))

-- | Matches an exact UTF-8 string.
string :: String -> Regex
string s = encodeUtf8Bytes (TE.encodeUtf8 (T.pack s))

encodeUtf8Bytes :: ByteString -> Regex
encodeUtf8Bytes = foldr (rSeq . rByte) REps . BS.unpack

{- | Matches any Unicode scalar value in the inclusive range @[lo .. hi]@,
compiled to minimal UTF-8 byte-sequence regular expressions.
Automatically skips the UTF-16 surrogate codepoint hole @0xD800..0xDFFF@.
-}
charRange :: Char -> Char -> Regex
charRange lo hi
  | lo > hi = RBot
  | ord hi <= 0x7F = rSet (BSet.range (fromIntegral (ord lo)) (fromIntegral (ord hi)))
  | otherwise =
      rAlts
        [ utf8ScalarRange a b
        | (a, b) <- splitSurrogates (ord lo) (ord hi)
        ]
 where
  splitSurrogates a b
    | b < 0xD800 || a > 0xDFFF = [(a, b)]
    | otherwise =
        [(a, 0xD7FF) | a <= 0xD7FF] <> [(0xE000, b) | b >= 0xE000]

  -- Split a surrogate-free scalar range by UTF-8 byte-length boundaries.
  utf8ScalarRange a b =
    rAlts
      [ utf8SameLenRange (max a loB) (min b hiB)
      | (loB, hiB) <-
          [ (0x0000, 0x007F)
          , (0x0080, 0x07FF)
          , (0x0800, 0xFFFF)
          , (0x10000, 0x10FFFF)
          ]
      , max a loB <= min b hiB
      ]

  utf8SameLenRange a b =
    let loBytes = BS.unpack (TE.encodeUtf8 (T.singleton (chr a)))
        hiBytes = BS.unpack (TE.encodeUtf8 (T.singleton (chr b)))
     in utf8SeqRange loBytes hiBytes

  contByte :: Regex
  contByte = RSet (BSet.range 0x80 0xBF)

  utf8SeqRange :: [Word8] -> [Word8] -> Regex
  utf8SeqRange [a] [b] = rSet (BSet.range a b)
  utf8SeqRange (a : as) (b : bs)
    | a == b = rSeq (rByte a) (utf8SeqRange as bs)
    | otherwise =
        let k = length as
            allLow = all (== 0x80) as
            allHigh = all (== 0xBF) bs
            midLo = if allLow then a else a + 1
            midHi = if allHigh then b else b - 1
            prefix =
              [ rSeq (rByte a) (utf8SeqRange as (replicate k 0xBF))
              | not allLow
              ]
            middle =
              [ rSeq (rSet (BSet.range midLo midHi)) (rRep k contByte)
              | midLo <= midHi
              ]
            suffix =
              [ rSeq (rByte b) (utf8SeqRange (replicate k 0x80) bs)
              | not allHigh
              ]
         in rAlts (prefix <> middle <> suffix)
  utf8SeqRange _ _ = RBot

oneOf :: [Char] -> Regex
oneOf cs
  | all (\c -> ord c <= 0x7F) cs = rSet (BSet.fromAsciiChars cs)
  | otherwise = rAlts (map char cs)

-- | Matches any single ASCII/raw byte not in the given character list, or any
-- UTF-8 scalar value not in the list if non-ASCII characters are supplied.
noneOf :: [Char] -> Regex
noneOf cs
  | all (\c -> ord c <= 0x7F) cs = rSet (BSet.complement (BSet.fromAsciiChars cs))
  | otherwise = rDiff anyChar (oneOf cs)

notByte :: Word8 -> Regex
notByte = rSet . BSet.complement . BSet.singleton

notChar :: Char -> Regex
notChar c = noneOf [c]

digit :: Regex
digit = rSet (BSet.range 0x30 0x39)

lower :: Regex
lower = rSet (BSet.range 0x61 0x7A)

upper :: Regex
upper = rSet (BSet.range 0x41 0x5A)

alpha :: Regex
alpha = rSet (BSet.union (BSet.range 0x61 0x7A) (BSet.range 0x41 0x5A))

alphaNum :: Regex
alphaNum =
  rSet $
    BSet.union
      (BSet.range 0x30 0x39)
      (BSet.union (BSet.range 0x61 0x7A) (BSet.range 0x41 0x5A))

hexDigit :: Regex
hexDigit =
  rSet $
    BSet.union
      (BSet.range 0x30 0x39)
      (BSet.union (BSet.range 0x61 0x66) (BSet.range 0x41 0x46))

space :: Regex
space = oneOf " \t\n\r\f\v"

-- ---------------------------------------------------------------------------
-- Nullability, Brzozowski derivatives & character-class partitioning
-- ---------------------------------------------------------------------------

nullable :: Regex -> Bool
nullable = \case
  RBot -> False
  REps -> True
  RSet _ -> False
  RSeq r s -> nullable r && nullable s
  RAlt rs -> any nullable rs
  RAnd rs -> all nullable rs
  RStar _ -> True
  RNot r -> not (nullable r)

deriv :: Word8 -> Regex -> Regex
deriv !b = \case
  RBot -> RBot
  REps -> RBot
  RSet bs -> if BSet.member b bs then REps else RBot
  RSeq r s ->
    let dr = rSeq (deriv b r) s
     in if nullable r
          then rAlt dr (deriv b s)
          else dr
  RAlt rs -> rAlts (map (deriv b) rs)
  RAnd rs -> rAnds (map (deriv b) rs)
  RStar r -> rSeq (deriv b r) (rStar r)
  RNot r -> rNot (deriv b r)

derivBytes :: ByteString -> Regex -> Regex
derivBytes bs r = BS.foldl' (flip deriv) r bs

matches :: Regex -> ByteString -> Bool
matches r bs = nullable (derivBytes bs r)

-- | Collect all 'ByteSet's appearing in leading (derivative-relevant) positions.
collectLeadSets :: Regex -> [ByteSet]
collectLeadSets = \case
  RBot -> []
  REps -> []
  RSet bs -> [bs]
  RSeq r s ->
    if nullable r
      then collectLeadSets r <> collectLeadSets s
      else collectLeadSets r
  RAlt rs -> concatMap collectLeadSets rs
  RAnd rs -> concatMap collectLeadSets rs
  RStar r -> collectLeadSets r
  RNot r -> collectLeadSets r

-- | Partition @[0x00 .. 0xFF]@ into equivalence classes such that all bytes in
-- the same class yield the exact same Brzozowski derivative for @r@.
charClasses :: Regex -> [ByteSet]
charClasses = BSet.partitionClasses . collectLeadSets

-- | Joint character-class partition for a vector of regexes (used for DFA lexers
-- and fused parser states).
charClassesMany :: [Regex] -> [ByteSet]
charClassesMany = BSet.partitionClasses . concatMap collectLeadSets
