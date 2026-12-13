module Hasp.Regex.ByteSet (
  ByteSet (..),
  empty,
  full,
  singleton,
  range,
  fromList,
  fromAsciiChars,
  isEmpty,
  isFull,
  member,
  size,
  union,
  intersection,
  complement,
  difference,
  isDisjoint,
  isSubsetOf,
  firstByte,
  toList,
  toRanges,
  partitionClasses,
  ByteSetPred (..),
  synthesizeByteSetPred,
  evalByteSetPred,
  asciiNibbleLo16,
) where

import Data.Bits (
  bit,
  countTrailingZeros,
  popCount,
  shiftL,
  testBit,
  xor,
  (.&.),
  (.|.),
 )
import qualified Data.Bits as Bits
import Data.Char (chr, isPrint, ord)
import Data.List (intercalate)
import Data.Word (Word64, Word8)
import Numeric (showHex)

-- | Exact 256-bit set of 'Word8' values (0x00..0xFF).
-- All set operations execute in O(1) via four 'Word64' bitmasks.
data ByteSet = ByteSet !Word64 !Word64 !Word64 !Word64
  deriving (Eq, Ord)

instance Show ByteSet where
  show bs
    | isEmpty bs = "ByteSet {}"
    | isFull bs = "ByteSet [0x00..0xFF]"
    | otherwise = "ByteSet [" <> intercalate ", " (map showRange (toRanges bs)) <> "]"
   where
    showRange (lo, hi)
      | lo == hi = showByte lo
      | otherwise = showByte lo <> ".." <> showByte hi
    showByte b
      | b >= 0x20 && b < 0x7F && isPrint (chr (fromIntegral b)) = "'" <> [chr (fromIntegral b)] <> "'"
      | otherwise = "0x" <> padHex (showHex b "")
    padHex [h] = ['0', h]
    padHex hs = hs

instance Semigroup ByteSet where
  (<>) = union

instance Monoid ByteSet where
  mempty = empty

empty :: ByteSet
empty = ByteSet 0 0 0 0

full :: ByteSet
full = ByteSet maxBound maxBound maxBound maxBound

singleton :: Word8 -> ByteSet
singleton b =
  let !i = fromIntegral b :: Int
      !q = i `div` 64
      !r = i `mod` 64
      !m = bit r :: Word64
   in case q of
        0 -> ByteSet m 0 0 0
        1 -> ByteSet 0 m 0 0
        2 -> ByteSet 0 0 m 0
        _ -> ByteSet 0 0 0 m

-- | Inclusive byte range @[lo .. hi]@. Returns 'empty' if @lo > hi@.
range :: Word8 -> Word8 -> ByteSet
range lo hi
  | lo > hi = empty
  | otherwise =
      ByteSet
        (wordRange 0 lo hi)
        (wordRange 64 lo hi)
        (wordRange 128 lo hi)
        (wordRange 192 lo hi)
 where
  wordRange :: Int -> Word8 -> Word8 -> Word64
  wordRange base wLo wHi =
    let !a = max 0 (fromIntegral wLo - base)
        !b = min 63 (fromIntegral wHi - base)
     in if a > b
          then 0
          else
            let !len = b - a + 1
                !mask = if len == 64 then maxBound else (1 `shiftL` len) - 1
             in mask `shiftL` a

fromList :: [Word8] -> ByteSet
fromList = foldl' (\acc b -> union acc (singleton b)) empty

-- | Construct a 'ByteSet' from ASCII characters (codepoints <= 0xFF).
fromAsciiChars :: [Char] -> ByteSet
fromAsciiChars = fromList . map (fromIntegral . ord)

isEmpty :: ByteSet -> Bool
isEmpty (ByteSet w0 w1 w2 w3) = (w0 .|. w1 .|. w2 .|. w3) == 0

isFull :: ByteSet -> Bool
isFull (ByteSet w0 w1 w2 w3) = (w0 .&. w1 .&. w2 .&. w3) == maxBound

member :: Word8 -> ByteSet -> Bool
member b (ByteSet w0 w1 w2 w3) =
  let !i = fromIntegral b :: Int
      !q = i `div` 64
      !r = i `mod` 64
   in case q of
        0 -> testBit w0 r
        1 -> testBit w1 r
        2 -> testBit w2 r
        _ -> testBit w3 r

size :: ByteSet -> Int
size (ByteSet w0 w1 w2 w3) = popCount w0 + popCount w1 + popCount w2 + popCount w3

union :: ByteSet -> ByteSet -> ByteSet
union (ByteSet a0 a1 a2 a3) (ByteSet b0 b1 b2 b3) =
  ByteSet (a0 .|. b0) (a1 .|. b1) (a2 .|. b2) (a3 .|. b3)

intersection :: ByteSet -> ByteSet -> ByteSet
intersection (ByteSet a0 a1 a2 a3) (ByteSet b0 b1 b2 b3) =
  ByteSet (a0 .&. b0) (a1 .&. b1) (a2 .&. b2) (a3 .&. b3)

complement :: ByteSet -> ByteSet
complement (ByteSet w0 w1 w2 w3) =
  ByteSet (Bits.complement w0) (Bits.complement w1) (Bits.complement w2) (Bits.complement w3)

difference :: ByteSet -> ByteSet -> ByteSet
difference a b = intersection a (complement b)

isDisjoint :: ByteSet -> ByteSet -> Bool
isDisjoint a b = isEmpty (intersection a b)

isSubsetOf :: ByteSet -> ByteSet -> Bool
isSubsetOf a b = isEmpty (difference a b)

-- | Lowest byte in the set, or 'Nothing' if empty.
-- Useful as a representative element when computing derivatives on a character class.
firstByte :: ByteSet -> Maybe Word8
firstByte (ByteSet w0 w1 w2 w3)
  | w0 /= 0 = Just (fromIntegral (countTrailingZeros w0))
  | w1 /= 0 = Just (fromIntegral (64 + countTrailingZeros w1))
  | w2 /= 0 = Just (fromIntegral (128 + countTrailingZeros w2))
  | w3 /= 0 = Just (fromIntegral (192 + countTrailingZeros w3))
  | otherwise = Nothing

toList :: ByteSet -> [Word8]
toList bs = [b | b <- [0 .. 255], member b bs]

-- | Decompose a 'ByteSet' into maximal contiguous inclusive ranges.
toRanges :: ByteSet -> [(Word8, Word8)]
toRanges bs = go (toList bs)
 where
  go [] = []
  go (x : xs) = extend x x xs

  extend lo hi [] = [(lo, hi)]
  extend lo hi (y : ys)
    | y == hi + 1 = extend lo y ys
    | otherwise = (lo, hi) : extend y y ys

{- | Compute the coarsest partition of @[0x00 .. 0xFF]@ refined by the given
collection of 'ByteSet's (Owens, Reppy & Turon 2009, §4.2).
All returned classes are non-empty, pairwise disjoint, and their union is 'full'.
-}
partitionClasses :: [ByteSet] -> [ByteSet]
partitionClasses = foldl' refine [full]
 where
  refine classes s
    | isEmpty s || isFull s = classes
    | otherwise = concatMap (splitClass s) classes

  splitClass s c =
    let !inside = intersection c s
        !outside = difference c s
     in [inside | not (isEmpty inside)] <> [outside | not (isEmpty outside)]

-- ---------------------------------------------------------------------------
-- Generic cost-ordered ByteSet predicate synthesizer
-- ---------------------------------------------------------------------------

-- | Compiled predicate form synthesized generically from any 'ByteSet'.
data ByteSetPred
  = PredEmpty
  | PredFull
  | PredSingle !Word8
  | PredRange !Word8 !Word8
  | -- | @(b .|. mask) `inRange` (lo', hi')@ — generalizes @[A-Za-z]@, @[A-Fa-f]@, @[eE]@, etc.
    PredOrRange !Word8 !Word8 !Word8
  | -- | 64-bit register bitmask: @b >= lo && b < lo + 64 && testBit mask (b - lo)@.
    PredBitmask64 !Word8 !Word64
  | -- | Two disjoint ranges when span >= 64 and not OR-foldable.
    PredRanges2 !Word8 !Word8 !Word8 !Word8
  | -- | Static 256-byte @.rodata@ lookup table.
    PredLut !ByteSet
  deriving (Eq, Show)

-- | Pure reference evaluator for 'ByteSetPred' (used for property verification).
evalByteSetPred :: ByteSetPred -> Word8 -> Bool
evalByteSetPred pred0 w = case pred0 of
  PredEmpty -> False
  PredFull -> True
  PredSingle c -> w == c
  PredRange lo hi -> w >= lo && w <= hi
  PredOrRange mask lo' hi' ->
    let w' = w .|. mask
     in w' >= lo' && w' <= hi'
  PredBitmask64 base mask64 ->
    let d = fromIntegral w - fromIntegral base :: Int
     in d >= 0 && d < 64 && testBit mask64 d
  PredRanges2 lo1 hi1 lo2 hi2 ->
    (w >= lo1 && w <= hi1) || (w >= lo2 && w <= hi2)
  PredLut bs -> member w bs

{- | Synthesize the cheapest exact membership test for any 'ByteSet' at compile time:
  1. Empty / Full / Singleton / Contiguous range
  2. Power-of-two OR-mask range (@(b | mask) in [lo', hi']@), verified over all 256 bytes
  3. 64-bit register bitmask when @maxByte - minByte < 64@ (zero memory loads)
  4. Two disjoint ranges when @span >= 64@
  5. Static 256-byte @.rodata@ lookup table
-}
synthesizeByteSetPred :: ByteSet -> ByteSetPred
synthesizeByteSetPred bs
  | isEmpty bs = PredEmpty
  | isFull bs = PredFull
  | otherwise = case toRanges bs of
      [(lo, hi)]
        | lo == hi -> PredSingle lo
        | otherwise -> PredRange lo hi
      ranges
        | Just (mask, lo', hi') <- tryOrRange bs ranges ->
            PredOrRange mask lo' hi'
        | Just (base, mask64) <- tryBitmask64 bs ranges ->
            PredBitmask64 base mask64
        | [(lo1, hi1), (lo2, hi2)] <- ranges ->
            PredRanges2 lo1 hi1 lo2 hi2
        | otherwise ->
            PredLut bs
 where
  tryOrRange :: ByteSet -> [(Word8, Word8)] -> Maybe (Word8, Word8, Word8)
  tryOrRange target ((lo0, hi0) : rest)
    | not (null rest)
    , all (\(lo, hi) -> hi - lo == hi0 - lo0) rest
    , let mask = foldr (\(lo, _) acc -> acc .|. (lo `xor` lo0)) 0 rest
    , mask /= 0
    , (lo0 .&. mask) == 0
    , let lo' = lo0 .|. mask
    , let hi' = hi0 .|. mask
    , fromList [w | w <- [0 .. 255], let w' = w .|. mask, w' >= lo' && w' <= hi'] == target =
        Just (mask, lo', hi')
  tryOrRange _ _ = Nothing

  tryBitmask64 :: ByteSet -> [(Word8, Word8)] -> Maybe (Word8, Word64)
  tryBitmask64 target ranges = case ranges of
    [] -> Nothing
    ((minB, _) : _) ->
      let maxB = snd (last ranges)
       in if fromIntegral maxB - fromIntegral minB < (64 :: Int)
            then
              let !mask64 =
                    foldr
                      (\w acc -> acc .|. bit (fromIntegral w - fromIntegral minB))
                      (0 :: Word64)
                      (toList target)
               in Just (minB, mask64)
            else Nothing

{- | Build the exact 16-byte low-nibble bitmask table for an ASCII 'ByteSet'
(any subset of @0..127@). For any byte @b@:

> member b bs  <==>  b < 128 && (lo16 !! (b .&. 0x0F)) `testBit` (b `shiftR` 4)

Because ASCII has only 8 high nibbles (@0..7@), every subset of @0..127@ is
represented with 100% precision in a single 16-byte @vpshufb@ table.
-}
asciiNibbleLo16 :: ByteSet -> [Word8]
asciiNibbleLo16 bs =
  [ foldr
      (\h acc -> if member (fromIntegral (h * 16 + lo)) bs then acc .|. (1 `shiftL` h) else acc)
      (0 :: Word8)
      [0 .. 7]
  | lo <- [0 .. 15]
  ]
