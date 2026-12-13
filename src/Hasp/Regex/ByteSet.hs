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
) where

import Data.Bits (
  bit,
  countTrailingZeros,
  popCount,
  shiftL,
  testBit,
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
