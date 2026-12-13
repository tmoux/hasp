{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UnliftedFFITypes #-}

#include "MachDeps.h"

module Hasp.Runtime (
  -- * Unboxed parser result types
  ParseRes#,
  ParseResUnit#,
  ParseResInt#,
  boolToTag#,
  tagToBool#,
  failDummy,

  -- * ByteString buffer primitives
  withBSBuf,
  readByteAddr#,
  sliceBS,
  parseIntAddr,
  scanUIntAddr#,
  scanUntil1Addr#,
  scanUntil2Addr#,
  scanUntil3Addr#,
  scanUntil4Addr#,
  scanWhileAsciiLutAddr#,
  matchLit2Addr#,
  matchLit3Addr#,
  matchLit4Addr#,
  matchLitOverlap4Addr#,
  coldErrorBS,
  coldTrailingErrorBS,

  -- * Text (UTF-8 ByteArray#) buffer primitives
  withTextBuf,
  readByteArray#,
  sliceText,
  parseIntByteArray,
  scanUIntByteArray#,
  scanUntil1ByteArray#,
  scanUntil2ByteArray#,
  scanUntil3ByteArray#,
  scanUntil4ByteArray#,
  matchLit2ByteArray#,
  matchLit3ByteArray#,
  matchLit4ByteArray#,
  matchLitOverlap4ByteArray#,
  coldErrorText,
  coldTrailingErrorText,

  -- * ShortByteString buffer primitives
  withSBSBuf,
  sliceSBS,
  coldErrorSBS,
  coldTrailingErrorSBS,

  -- * String convenience primitives (UTF-8 ByteString-backed)
  withStringBuf,
  sliceStringFromBS,
  coldErrorString,
  coldTrailingErrorString,

  -- * Unboxed comparison helpers
  inRange#,
  inOrRange#,
  inBitmask64#,
  lutLookup#,
  eqInt#,
  geInt#,
  addInt#,
  subInt#,

  -- * Error table builder
  buildErrorTable,
) where

import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Internal as BSI
import Data.ByteString.Short (ShortByteString)
import qualified Data.ByteString.Short as SBS
import qualified Data.ByteString.Short.Internal as SBSI
import qualified Data.IntMap.Strict as IM
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Array as TA
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import qualified Data.Text.Internal as TI
import GHC.Exts (
  Addr#,
  ByteArray#,
  Int (..),
  Int#,
  Word#,
  and#,
  andI#,
  ctz#,
  dataToTag#,
  eqWord#,
  indexWord16OffAddr#,
  indexWord32OffAddr#,
  indexWord8Array#,
  indexWord8ArrayAsWord#,
  indexWord8ArrayAsWord16#,
  indexWord8ArrayAsWord32#,
  indexWord8OffAddr#,
  indexWordOffAddr#,
  int2Word#,
  leWord#,
  ltWord#,
  minusWord#,
  not#,
  or#,
  plusAddr#,
  runRW#,
  sizeofByteArray#,
  tagToEnum#,
  timesWord#,
  touch#,
  uncheckedShiftRL#,
  word16ToWord#,
  word2Int#,
  word32ToWord#,
  word8ToWord#,
  xor#,
  (*#),
  (+#),
  (-#),
  (<#),
  (<=#),
  (==#),
  (>=#),
 )
import GHC.ForeignPtr (ForeignPtr (..), plusForeignPtr)
import Hasp.Error (ErrorItem (..), ParseError, makeParseError)

-- ---------------------------------------------------------------------------
-- Unboxed parser result type
-- ---------------------------------------------------------------------------

-- | Zero-allocation flat unboxed result returned by generated fused parser workers:
-- @(# tag#, posOrFailOff#, value #)@ where @tag# == 0#@ indicates success
-- @(pos#, value)@ and @tag# > 0#@ indicates failure @(failOff#, tag# - 1#)@.
-- Using a flat unboxed tuple (instead of an unboxed sum) allows GHC's CPR
-- analysis to unbox single-constructor return values across parser calls, and
-- @0#@ as the success tag compiles to a single @test/jz@ check.
type ParseRes# a = (# Int#, Int#, a #)

-- | 2-register unboxed result for unit / value-discarded parser states.
type ParseResUnit# = (# Int#, Int# #)

-- | 3-register unboxed result for 'Int' / 'Bool' parser states (zero heap boxing).
type ParseResInt# = (# Int#, Int#, Int# #)

{-# INLINE boolToTag# #-}
boolToTag# :: Bool -> Int#
boolToTag# !b = dataToTag# b

{-# INLINE tagToBool# #-}
tagToBool# :: Int# -> Bool
tagToBool# x# = tagToEnum# x#

-- | Diverging placeholder stored in the value slot of a failed 'ParseRes#'.
-- Never evaluated on failure paths; kept NOINLINE to avoid code-size bloat.
{-# NOINLINE failDummy #-}
failDummy :: a
failDummy = errorWithoutStackTrace "Hasp.Runtime: unreachable failure payload"

-- ---------------------------------------------------------------------------
-- Unboxed arithmetic / dispatch helpers (always inlined)
-- ---------------------------------------------------------------------------

{-# INLINE inRange# #-}
inRange# :: Int# -> Int# -> Int# -> Int#
inRange# b# lo# hi# =
  leWord# (minusWord# (int2Word# b#) (int2Word# lo#)) (int2Word# (hi# -# lo#))

-- | Generic OR-folded range check: @(b .|. mask) `inRange` [lo', hi']@.
-- Subsumes @[A-Za-z]@, @[A-Fa-f]@, @[eE]@, and any power-of-two bit-masked range.
{-# INLINE inOrRange# #-}
inOrRange# :: Int# -> Int# -> Int# -> Int# -> Int#
inOrRange# b# mask# lo'# hi'# =
  leWord# (minusWord# (or# (int2Word# b#) (int2Word# mask#)) (int2Word# lo'#)) (int2Word# (hi'# -# lo'#))

-- | Single-register 64-bit bitmask membership test for sets spanning @< 64@ bytes.
{-# INLINE inBitmask64# #-}
inBitmask64# :: Int# -> Int# -> Word# -> Int#
inBitmask64# b# base# mask# =
  let !d# = b# -# base#
   in case ltWord# (int2Word# d#) 64## of
        1# -> word2Int# (and# (uncheckedShiftRL# mask# d#) 1##)
        _ -> 0#

{-# INLINE lutLookup# #-}
lutLookup# :: Addr# -> Int# -> Int#
lutLookup# tbl# b# = readByteAddr# tbl# b#

{-# INLINE eqInt# #-}
eqInt# :: Int# -> Int# -> Int#
eqInt# = (==#)

{-# INLINE geInt# #-}
geInt# :: Int# -> Int# -> Int#
geInt# = (>=#)

{-# INLINE addInt# #-}
addInt# :: Int# -> Int# -> Int#
addInt# = (+#)

{-# INLINE subInt# #-}
subInt# :: Int# -> Int# -> Int#
subInt# = (-#)

-- ---------------------------------------------------------------------------
-- ByteString backend primitives
-- ---------------------------------------------------------------------------

{-# INLINE withBSBuf #-}
withBSBuf :: ByteString -> (Addr# -> Int# -> Int# -> r) -> r
withBSBuf (BSI.BS (ForeignPtr addr# fpContents) (I# len#)) k =
  case runRW#
    ( \s ->
        case k addr# 0# len# of
          !res -> case touch# fpContents s of
            s' -> (# s', res #)
    ) of
    (# _, res #) -> res

{-# INLINE readByteAddr# #-}
readByteAddr# :: Addr# -> Int# -> Int#
readByteAddr# addr# i# = word2Int# (word8ToWord# (indexWord8OffAddr# addr# i#))

{-# INLINE sliceBS #-}
sliceBS :: ByteString -> Int# -> Int# -> ByteString
sliceBS (BSI.BS fp _) start# end# =
  BSI.BS (plusForeignPtr fp (I# start#)) (I# (end# -# start#))

{-# INLINE parseIntAddr #-}
parseIntAddr :: Addr# -> Int# -> Int# -> Int
parseIntAddr addr# start# end#
  | 1# <- start# >=# end# = 0
  | otherwise =
      case readByteAddr# addr# start# of
        45# -> negate (go (start# +# 1#) 0#) -- '-'
        43# -> go (start# +# 1#) 0# -- '+'
        _ -> go start# 0#
 where
  go i# acc#
    | 1# <- i# >=# end# = I# acc#
    | otherwise =
        let b# = readByteAddr# addr# i#
            d# = b# -# 48#
         in go (i# +# 1#) ((acc# +# acc# +# acc# +# acc# +# acc#) +# (acc# +# acc# +# acc# +# acc# +# acc#) +# d#)

{-# INLINE scanUIntAddr# #-}
scanUIntAddr# :: Addr# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
scanUIntAddr# addr# acc0# i0# end# =
  case i0# +# 2# <# end# of
    1# ->
      let !d1# = readByteAddr# addr# i0# -# 48#
       in case leWord# (int2Word# d1#) 9## of
            1# ->
              let !acc1# = (acc0# *# 10#) +# d1#
                  !d2# = readByteAddr# addr# (i0# +# 1#) -# 48#
               in case leWord# (int2Word# d2#) 9## of
                    1# ->
                      let !acc2# = (acc1# *# 10#) +# d2#
                          !d3# = readByteAddr# addr# (i0# +# 2#) -# 48#
                       in case leWord# (int2Word# d3#) 9## of
                            1# -> go ((acc2# *# 10#) +# d3#) (i0# +# 3#)
                            _ -> (# acc2#, i0# +# 2# #)
                    _ -> (# acc1#, i0# +# 1# #)
            _ -> (# acc0#, i0# #)
    _ -> go acc0# i0#
 where
  go acc# i# =
    case i# >=# end# of
      1# -> (# acc#, i# #)
      _ ->
        let !b# = readByteAddr# addr# i#
            !d# = b# -# 48#
         in case leWord# (int2Word# d#) 9## of
              1# -> go ((acc# *# 10#) +# d#) (i# +# 1#)
              _ -> (# acc#, i# #)

-- ---------------------------------------------------------------------------
-- Portable AVX2 / SSE2 SIMD C kernels (unsafe FFI, runtime CPU dispatch)
-- ---------------------------------------------------------------------------

foreign import ccall unsafe "hasp_scan_until1"
  c_hasp_scan_until1 :: Addr# -> Int# -> Int# -> Int# -> Int#

foreign import ccall unsafe "hasp_scan_until2"
  c_hasp_scan_until2 :: Addr# -> Int# -> Int# -> Int# -> Int# -> Int#

foreign import ccall unsafe "hasp_scan_until3"
  c_hasp_scan_until3 :: Addr# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#

foreign import ccall unsafe "hasp_scan_until4"
  c_hasp_scan_until4 :: Addr# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#

foreign import ccall unsafe "hasp_scan_while_ascii_lut"
  c_hasp_scan_while_ascii_lut :: Addr# -> Int# -> Int# -> Addr# -> Int#

{-# INLINE scanWhileAsciiLutAddr# #-}
scanWhileAsciiLutAddr# :: Addr# -> Int# -> Int# -> Addr# -> Int#
scanWhileAsciiLutAddr# = c_hasp_scan_while_ascii_lut

-- ---------------------------------------------------------------------------
-- 64-bit SWAR + AVX2 hybrid stop-byte scanners
-- (inline 8-byte SWAR for short tokens <= 8B, AVX2 32B/iter for longer runs)
-- ---------------------------------------------------------------------------

#if WORD_SIZE_IN_BITS == 64 && !defined(WORDS_BIGENDIAN)
{-# INLINE splatByte# #-}
splatByte# :: Int# -> Word#
splatByte# c# = timesWord# (int2Word# c#) 0x0101010101010101##

{-# INLINE hasByte# #-}
hasByte# :: Word# -> Word# -> Word#
hasByte# w# mask# =
  let !x# = xor# w# mask#
   in and# (and# (minusWord# x# 0x0101010101010101##) (not# x#)) 0x8080808080808080##
#endif

{-# INLINE scanUntil1Addr# #-}
scanUntil1Addr# :: Addr# -> Int# -> Int# -> Int# -> Int#
scanUntil1Addr# addr# i0# end# c1# =
#if WORD_SIZE_IN_BITS == 64 && !defined(WORDS_BIGENDIAN)
  case i0# <=# end8# of
    1# ->
      let !w# = indexWordOffAddr# (plusAddr# addr# i0#) 0#
          !m# = hasByte# w# m1#
       in case m# of
            0## ->
              let !i1# = i0# +# 8#
               in case i1# +# 32# <=# end# of
                    1# -> c_hasp_scan_until1 addr# i1# end# c1#
                    _ -> go8 i1#
            _ -> i0# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
    _ -> go1 i0#
 where
  !m1# = splatByte# c1#
  !end8# = end# -# 8#
  go8 i# =
    case i# <=# end8# of
      1# ->
        let !w# = indexWordOffAddr# (plusAddr# addr# i#) 0#
            !m# = hasByte# w# m1#
         in case m# of
              0## -> go8 (i# +# 8#)
              _ -> i# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
      _ -> go1 i#
#else
  go1 i0#
 where
#endif
  go1 i# =
    case i# >=# end# of
      1# -> i#
      _ ->
        let !b# = readByteAddr# addr# i#
         in case b# ==# c1# of
              1# -> i#
              _ -> go1 (i# +# 1#)

{-# INLINE scanUntil2Addr# #-}
scanUntil2Addr# :: Addr# -> Int# -> Int# -> Int# -> Int# -> Int#
scanUntil2Addr# addr# i0# end# c1# c2# =
#if WORD_SIZE_IN_BITS == 64 && !defined(WORDS_BIGENDIAN)
  case i0# <=# end8# of
    1# ->
      let !w# = indexWordOffAddr# (plusAddr# addr# i0#) 0#
          !m# = or# (hasByte# w# m1#) (hasByte# w# m2#)
       in case m# of
            0## ->
              let !i1# = i0# +# 8#
               in case i1# +# 32# <=# end# of
                    1# -> c_hasp_scan_until2 addr# i1# end# c1# c2#
                    _ -> go8 i1#
            _ -> i0# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
    _ -> go1 i0#
 where
  !m1# = splatByte# c1#
  !m2# = splatByte# c2#
  !end8# = end# -# 8#
  go8 i# =
    case i# <=# end8# of
      1# ->
        let !w# = indexWordOffAddr# (plusAddr# addr# i#) 0#
            !m# = or# (hasByte# w# m1#) (hasByte# w# m2#)
         in case m# of
              0## -> go8 (i# +# 8#)
              _ -> i# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
      _ -> go1 i#
#else
  go1 i0#
 where
#endif
  go1 i# =
    case i# >=# end# of
      1# -> i#
      _ ->
        let !b# = readByteAddr# addr# i#
         in case b# ==# c1# of
              1# -> i#
              _ -> case b# ==# c2# of
                1# -> i#
                _ -> go1 (i# +# 1#)

{-# INLINE scanUntil3Addr# #-}
scanUntil3Addr# :: Addr# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#
scanUntil3Addr# addr# i0# end# c1# c2# c3# =
#if WORD_SIZE_IN_BITS == 64 && !defined(WORDS_BIGENDIAN)
  case i0# <=# end8# of
    1# ->
      let !w# = indexWordOffAddr# (plusAddr# addr# i0#) 0#
          !m# = or# (or# (hasByte# w# m1#) (hasByte# w# m2#)) (hasByte# w# m3#)
       in case m# of
            0## ->
              let !i1# = i0# +# 8#
               in case i1# +# 32# <=# end# of
                    1# -> c_hasp_scan_until3 addr# i1# end# c1# c2# c3#
                    _ -> go8 i1#
            _ -> i0# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
    _ -> go1 i0#
 where
  !m1# = splatByte# c1#
  !m2# = splatByte# c2#
  !m3# = splatByte# c3#
  !end8# = end# -# 8#
  go8 i# =
    case i# <=# end8# of
      1# ->
        let !w# = indexWordOffAddr# (plusAddr# addr# i#) 0#
            !m# = or# (or# (hasByte# w# m1#) (hasByte# w# m2#)) (hasByte# w# m3#)
         in case m# of
              0## -> go8 (i# +# 8#)
              _ -> i# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
      _ -> go1 i#
#else
  go1 i0#
 where
#endif
  go1 i# =
    case i# >=# end# of
      1# -> i#
      _ ->
        let !b# = readByteAddr# addr# i#
         in case b# ==# c1# of
              1# -> i#
              _ -> case b# ==# c2# of
                1# -> i#
                _ -> case b# ==# c3# of
                  1# -> i#
                  _ -> go1 (i# +# 1#)

{-# INLINE scanUntil4Addr# #-}
scanUntil4Addr# :: Addr# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#
scanUntil4Addr# addr# i0# end# c1# c2# c3# c4# =
#if WORD_SIZE_IN_BITS == 64 && !defined(WORDS_BIGENDIAN)
  case i0# <=# end8# of
    1# ->
      let !w# = indexWordOffAddr# (plusAddr# addr# i0#) 0#
          !m# = or# (or# (hasByte# w# m1#) (hasByte# w# m2#)) (or# (hasByte# w# m3#) (hasByte# w# m4#))
       in case m# of
            0## ->
              let !i1# = i0# +# 8#
               in case i1# +# 32# <=# end# of
                    1# -> c_hasp_scan_until4 addr# i1# end# c1# c2# c3# c4#
                    _ -> go8 i1#
            _ -> i0# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
    _ -> go1 i0#
 where
  !m1# = splatByte# c1#
  !m2# = splatByte# c2#
  !m3# = splatByte# c3#
  !m4# = splatByte# c4#
  !end8# = end# -# 8#
  go8 i# =
    case i# <=# end8# of
      1# ->
        let !w# = indexWordOffAddr# (plusAddr# addr# i#) 0#
            !m# = or# (or# (hasByte# w# m1#) (hasByte# w# m2#)) (or# (hasByte# w# m3#) (hasByte# w# m4#))
         in case m# of
              0## -> go8 (i# +# 8#)
              _ -> i# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
      _ -> go1 i#
#else
  go1 i0#
 where
#endif
  go1 i# =
    case i# >=# end# of
      1# -> i#
      _ ->
        let !b# = readByteAddr# addr# i#
         in case b# ==# c1# of
              1# -> i#
              _ -> case b# ==# c2# of
                1# -> i#
                _ -> case b# ==# c3# of
                  1# -> i#
                  _ -> case b# ==# c4# of
                    1# -> i#
                    _ -> go1 (i# +# 1#)

-- ---------------------------------------------------------------------------
-- Multi-byte fixed literal matchers (2..8 bytes in 1..2 loads)
-- ---------------------------------------------------------------------------

{-# INLINE matchLit2Addr# #-}
matchLit2Addr# :: Addr# -> Int# -> Int# -> Word# -> Int#
matchLit2Addr# addr# i# end# expected# =
  case (i# +# 2#) <=# end# of
    1# ->
#if !defined(WORDS_BIGENDIAN)
      eqWord# (word16ToWord# (indexWord16OffAddr# (plusAddr# addr# i#) 0#)) expected#
#else
      andI#
        (eqWord# (int2Word# (readByteAddr# addr# i#)) (and# expected# 0xFF##))
        (eqWord# (int2Word# (readByteAddr# addr# (i# +# 1#))) (uncheckedShiftRL# expected# 8#))
#endif
    _ -> 0#

{-# INLINE matchLit3Addr# #-}
matchLit3Addr# :: Addr# -> Int# -> Int# -> Word# -> Word# -> Int#
matchLit3Addr# addr# i# end# w0# w1# =
  case (i# +# 3#) <=# end# of
    1# ->
#if !defined(WORDS_BIGENDIAN)
      andI#
        (eqWord# (word16ToWord# (indexWord16OffAddr# (plusAddr# addr# i#) 0#)) w0#)
        (eqWord# (word16ToWord# (indexWord16OffAddr# (plusAddr# addr# (i# +# 1#)) 0#)) w1#)
#else
      andI#
        (andI#
          (eqWord# (int2Word# (readByteAddr# addr# i#)) (and# w0# 0xFF##))
          (eqWord# (int2Word# (readByteAddr# addr# (i# +# 1#))) (uncheckedShiftRL# w0# 8#)))
        (eqWord# (int2Word# (readByteAddr# addr# (i# +# 2#))) (uncheckedShiftRL# w1# 8#))
#endif
    _ -> 0#

{-# INLINE matchLit4Addr# #-}
matchLit4Addr# :: Addr# -> Int# -> Int# -> Word# -> Int#
matchLit4Addr# addr# i# end# expected# =
  case (i# +# 4#) <=# end# of
    1# ->
#if !defined(WORDS_BIGENDIAN)
      eqWord# (word32ToWord# (indexWord32OffAddr# (plusAddr# addr# i#) 0#)) expected#
#else
      andI#
        (andI#
          (eqWord# (int2Word# (readByteAddr# addr# i#)) (and# expected# 0xFF##))
          (eqWord# (int2Word# (readByteAddr# addr# (i# +# 1#))) (and# (uncheckedShiftRL# expected# 8#) 0xFF##)))
        (andI#
          (eqWord# (int2Word# (readByteAddr# addr# (i# +# 2#))) (and# (uncheckedShiftRL# expected# 16#) 0xFF##))
          (eqWord# (int2Word# (readByteAddr# addr# (i# +# 3#))) (uncheckedShiftRL# expected# 24#)))
#endif
    _ -> 0#

{-# INLINE matchLitOverlap4Addr# #-}
matchLitOverlap4Addr# :: Addr# -> Int# -> Int# -> Int# -> Int# -> Word# -> Word# -> Int#
matchLitOverlap4Addr# addr# i# end# len# off2# w0# w1# =
  case (i# +# len#) <=# end# of
    1# ->
#if !defined(WORDS_BIGENDIAN)
      andI#
        (eqWord# (word32ToWord# (indexWord32OffAddr# (plusAddr# addr# i#) 0#)) w0#)
        (eqWord# (word32ToWord# (indexWord32OffAddr# (plusAddr# addr# (i# +# off2#)) 0#)) w1#)
#else
      andI#
        (matchLit4Addr# addr# i# end# w0#)
        (matchLit4Addr# addr# (i# +# off2#) end# w1#)
#endif
    _ -> 0#

{-# NOINLINE coldErrorBS #-}
coldErrorBS :: String -> ByteString -> Int -> Int -> Int -> IM.IntMap [ErrorItem] -> ParseError
coldErrorBS srcName bs baseOff failOff errId errTable =
  let relOff = failOff - baseOff
      unexp =
        if relOff >= BS.length bs
          then Just EndOfInput
          else Just (UnexpectedByte (BS.index bs relOff))
      exps = IM.findWithDefault [] errId errTable
   in makeParseError srcName bs relOff unexp exps

{-# NOINLINE coldTrailingErrorBS #-}
coldTrailingErrorBS :: String -> ByteString -> Int -> Int -> ParseError
coldTrailingErrorBS srcName bs baseOff failOff =
  let relOff = failOff - baseOff
      unexp =
        if relOff >= BS.length bs
          then Just EndOfInput
          else Just (UnexpectedByte (BS.index bs relOff))
   in makeParseError srcName bs relOff unexp [EndOfInput]

-- ---------------------------------------------------------------------------
-- Text (UTF-8 ByteArray#) backend primitives — ZERO COPY!
-- ---------------------------------------------------------------------------

{-# INLINE withTextBuf #-}
withTextBuf :: Text -> (ByteArray# -> Int# -> Int# -> r) -> r
withTextBuf (TI.Text (TA.ByteArray ba#) (I# off#) (I# len#)) k =
  k ba# off# (off# +# len#)

{-# INLINE readByteArray# #-}
readByteArray# :: ByteArray# -> Int# -> Int#
readByteArray# ba# i# = word2Int# (word8ToWord# (indexWord8Array# ba# i#))

{-# INLINE sliceText #-}
sliceText :: Text -> Int# -> Int# -> Text
sliceText (TI.Text arr _ _) start# end# =
  TI.Text arr (I# start#) (I# (end# -# start#))

{-# INLINE parseIntByteArray #-}
parseIntByteArray :: ByteArray# -> Int# -> Int# -> Int
parseIntByteArray ba# start# end#
  | 1# <- start# >=# end# = 0
  | otherwise =
      case readByteArray# ba# start# of
        45# -> negate (go (start# +# 1#) 0#) -- '-'
        43# -> go (start# +# 1#) 0# -- '+'
        _ -> go start# 0#
 where
  go i# acc#
    | 1# <- i# >=# end# = I# acc#
    | otherwise =
        let b# = readByteArray# ba# i#
            d# = b# -# 48#
         in go (i# +# 1#) ((acc# +# acc# +# acc# +# acc# +# acc#) +# (acc# +# acc# +# acc# +# acc# +# acc#) +# d#)

{-# INLINE scanUIntByteArray# #-}
scanUIntByteArray# :: ByteArray# -> Int# -> Int# -> Int# -> (# Int#, Int# #)
scanUIntByteArray# ba# acc0# i0# end# =
  case i0# +# 2# <# end# of
    1# ->
      let !d1# = readByteArray# ba# i0# -# 48#
       in case leWord# (int2Word# d1#) 9## of
            1# ->
              let !acc1# = (acc0# *# 10#) +# d1#
                  !d2# = readByteArray# ba# (i0# +# 1#) -# 48#
               in case leWord# (int2Word# d2#) 9## of
                    1# ->
                      let !acc2# = (acc1# *# 10#) +# d2#
                          !d3# = readByteArray# ba# (i0# +# 2#) -# 48#
                       in case leWord# (int2Word# d3#) 9## of
                            1# -> go ((acc2# *# 10#) +# d3#) (i0# +# 3#)
                            _ -> (# acc2#, i0# +# 2# #)
                    _ -> (# acc1#, i0# +# 1# #)
            _ -> (# acc0#, i0# #)
    _ -> go acc0# i0#
 where
  go acc# i# =
    case i# >=# end# of
      1# -> (# acc#, i# #)
      _ ->
        let !b# = readByteArray# ba# i#
            !d# = b# -# 48#
         in case leWord# (int2Word# d#) 9## of
              1# -> go ((acc# *# 10#) +# d#) (i# +# 1#)
              _ -> (# acc#, i# #)

{-# INLINE scanUntil1ByteArray# #-}
scanUntil1ByteArray# :: ByteArray# -> Int# -> Int# -> Int# -> Int#
scanUntil1ByteArray# ba# i0# end# c1# =
#if WORD_SIZE_IN_BITS == 64 && !defined(WORDS_BIGENDIAN)
  go8 i0#
 where
  !m1# = splatByte# c1#
  !end8# = end# -# 8#
  go8 i# =
    case i# <=# end8# of
      1# ->
        let !w# = indexWord8ArrayAsWord# ba# i#
            !m# = hasByte# w# m1#
         in case m# of
              0## -> go8 (i# +# 8#)
              _ -> i# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
      _ -> go1 i#
#else
  go1 i0#
 where
#endif
  go1 i# =
    case i# >=# end# of
      1# -> i#
      _ ->
        let !b# = readByteArray# ba# i#
         in case b# ==# c1# of
              1# -> i#
              _ -> go1 (i# +# 1#)

{-# INLINE scanUntil2ByteArray# #-}
scanUntil2ByteArray# :: ByteArray# -> Int# -> Int# -> Int# -> Int# -> Int#
scanUntil2ByteArray# ba# i0# end# c1# c2# =
#if WORD_SIZE_IN_BITS == 64 && !defined(WORDS_BIGENDIAN)
  go8 i0#
 where
  !m1# = splatByte# c1#
  !m2# = splatByte# c2#
  !end8# = end# -# 8#
  go8 i# =
    case i# <=# end8# of
      1# ->
        let !w# = indexWord8ArrayAsWord# ba# i#
            !m# = or# (hasByte# w# m1#) (hasByte# w# m2#)
         in case m# of
              0## -> go8 (i# +# 8#)
              _ -> i# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
      _ -> go1 i#
#else
  go1 i0#
 where
#endif
  go1 i# =
    case i# >=# end# of
      1# -> i#
      _ ->
        let !b# = readByteArray# ba# i#
         in case b# ==# c1# of
              1# -> i#
              _ -> case b# ==# c2# of
                1# -> i#
                _ -> go1 (i# +# 1#)

{-# INLINE scanUntil3ByteArray# #-}
scanUntil3ByteArray# :: ByteArray# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#
scanUntil3ByteArray# ba# i0# end# c1# c2# c3# =
#if WORD_SIZE_IN_BITS == 64 && !defined(WORDS_BIGENDIAN)
  go8 i0#
 where
  !m1# = splatByte# c1#
  !m2# = splatByte# c2#
  !m3# = splatByte# c3#
  !end8# = end# -# 8#
  go8 i# =
    case i# <=# end8# of
      1# ->
        let !w# = indexWord8ArrayAsWord# ba# i#
            !m# = or# (or# (hasByte# w# m1#) (hasByte# w# m2#)) (hasByte# w# m3#)
         in case m# of
              0## -> go8 (i# +# 8#)
              _ -> i# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
      _ -> go1 i#
#else
  go1 i0#
 where
#endif
  go1 i# =
    case i# >=# end# of
      1# -> i#
      _ ->
        let !b# = readByteArray# ba# i#
         in case b# ==# c1# of
              1# -> i#
              _ -> case b# ==# c2# of
                1# -> i#
                _ -> case b# ==# c3# of
                  1# -> i#
                  _ -> go1 (i# +# 1#)

{-# INLINE scanUntil4ByteArray# #-}
scanUntil4ByteArray# :: ByteArray# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#
scanUntil4ByteArray# ba# i0# end# c1# c2# c3# c4# =
#if WORD_SIZE_IN_BITS == 64 && !defined(WORDS_BIGENDIAN)
  go8 i0#
 where
  !m1# = splatByte# c1#
  !m2# = splatByte# c2#
  !m3# = splatByte# c3#
  !m4# = splatByte# c4#
  !end8# = end# -# 8#
  go8 i# =
    case i# <=# end8# of
      1# ->
        let !w# = indexWord8ArrayAsWord# ba# i#
            !m# = or# (or# (hasByte# w# m1#) (hasByte# w# m2#)) (or# (hasByte# w# m3#) (hasByte# w# m4#))
         in case m# of
              0## -> go8 (i# +# 8#)
              _ -> i# +# word2Int# (uncheckedShiftRL# (ctz# m#) 3#)
      _ -> go1 i#
#else
  go1 i0#
 where
#endif
  go1 i# =
    case i# >=# end# of
      1# -> i#
      _ ->
        let !b# = readByteArray# ba# i#
         in case b# ==# c1# of
              1# -> i#
              _ -> case b# ==# c2# of
                1# -> i#
                _ -> case b# ==# c3# of
                  1# -> i#
                  _ -> case b# ==# c4# of
                    1# -> i#
                    _ -> go1 (i# +# 1#)

{-# INLINE matchLit2ByteArray# #-}
matchLit2ByteArray# :: ByteArray# -> Int# -> Int# -> Word# -> Int#
matchLit2ByteArray# ba# i# end# expected# =
  case (i# +# 2#) <=# end# of
    1# ->
#if !defined(WORDS_BIGENDIAN)
      eqWord# (word16ToWord# (indexWord8ArrayAsWord16# ba# i#)) expected#
#else
      andI#
        (eqWord# (int2Word# (readByteArray# ba# i#)) (and# expected# 0xFF##))
        (eqWord# (int2Word# (readByteArray# ba# (i# +# 1#))) (uncheckedShiftRL# expected# 8#))
#endif
    _ -> 0#

{-# INLINE matchLit3ByteArray# #-}
matchLit3ByteArray# :: ByteArray# -> Int# -> Int# -> Word# -> Word# -> Int#
matchLit3ByteArray# ba# i# end# w0# w1# =
  case (i# +# 3#) <=# end# of
    1# ->
#if !defined(WORDS_BIGENDIAN)
      andI#
        (eqWord# (word16ToWord# (indexWord8ArrayAsWord16# ba# i#)) w0#)
        (eqWord# (word16ToWord# (indexWord8ArrayAsWord16# ba# (i# +# 1#))) w1#)
#else
      andI#
        (andI#
          (eqWord# (int2Word# (readByteArray# ba# i#)) (and# w0# 0xFF##))
          (eqWord# (int2Word# (readByteArray# ba# (i# +# 1#))) (uncheckedShiftRL# w0# 8#)))
        (eqWord# (int2Word# (readByteArray# ba# (i# +# 2#))) (uncheckedShiftRL# w1# 8#))
#endif
    _ -> 0#

{-# INLINE matchLit4ByteArray# #-}
matchLit4ByteArray# :: ByteArray# -> Int# -> Int# -> Word# -> Int#
matchLit4ByteArray# ba# i# end# expected# =
  case (i# +# 4#) <=# end# of
    1# ->
#if !defined(WORDS_BIGENDIAN)
      eqWord# (word32ToWord# (indexWord8ArrayAsWord32# ba# i#)) expected#
#else
      andI#
        (andI#
          (eqWord# (int2Word# (readByteArray# ba# i#)) (and# expected# 0xFF##))
          (eqWord# (int2Word# (readByteArray# ba# (i# +# 1#))) (and# (uncheckedShiftRL# expected# 8#) 0xFF##)))
        (andI#
          (eqWord# (int2Word# (readByteArray# ba# (i# +# 2#))) (and# (uncheckedShiftRL# expected# 16#) 0xFF##))
          (eqWord# (int2Word# (readByteArray# ba# (i# +# 3#))) (uncheckedShiftRL# expected# 24#)))
#endif
    _ -> 0#

{-# INLINE matchLitOverlap4ByteArray# #-}
matchLitOverlap4ByteArray# :: ByteArray# -> Int# -> Int# -> Int# -> Int# -> Word# -> Word# -> Int#
matchLitOverlap4ByteArray# ba# i# end# len# off2# w0# w1# =
  case (i# +# len#) <=# end# of
    1# ->
#if !defined(WORDS_BIGENDIAN)
      andI#
        (eqWord# (word32ToWord# (indexWord8ArrayAsWord32# ba# i#)) w0#)
        (eqWord# (word32ToWord# (indexWord8ArrayAsWord32# ba# (i# +# off2#))) w1#)
#else
      andI#
        (matchLit4ByteArray# ba# i# end# w0#)
        (matchLit4ByteArray# ba# (i# +# off2#) end# w1#)
#endif
    _ -> 0#

{-# NOINLINE coldErrorText #-}
coldErrorText :: String -> Text -> Int -> Int -> Int -> IM.IntMap [ErrorItem] -> ParseError
coldErrorText srcName txt baseOff failOff errId errTable =
  coldErrorBS srcName (TE.encodeUtf8 txt) baseOff failOff errId errTable

{-# NOINLINE coldTrailingErrorText #-}
coldTrailingErrorText :: String -> Text -> Int -> Int -> ParseError
coldTrailingErrorText srcName txt baseOff failOff =
  coldTrailingErrorBS srcName (TE.encodeUtf8 txt) baseOff failOff

-- ---------------------------------------------------------------------------
-- ShortByteString backend primitives
-- ---------------------------------------------------------------------------

{-# INLINE withSBSBuf #-}
withSBSBuf :: ShortByteString -> (ByteArray# -> Int# -> Int# -> r) -> r
withSBSBuf (SBSI.SBS ba#) k = k ba# 0# (sizeofByteArray# ba#)

{-# INLINE sliceSBS #-}
sliceSBS :: ShortByteString -> Int# -> Int# -> ShortByteString
sliceSBS sbs start# end# =
  SBS.take (I# (end# -# start#)) (SBS.drop (I# start#) sbs)

{-# NOINLINE coldErrorSBS #-}
coldErrorSBS :: String -> ShortByteString -> Int -> Int -> Int -> IM.IntMap [ErrorItem] -> ParseError
coldErrorSBS srcName sbs baseOff failOff errId errTable =
  coldErrorBS srcName (SBS.fromShort sbs) baseOff failOff errId errTable

{-# NOINLINE coldTrailingErrorSBS #-}
coldTrailingErrorSBS :: String -> ShortByteString -> Int -> Int -> ParseError
coldTrailingErrorSBS srcName sbs baseOff failOff =
  coldTrailingErrorBS srcName (SBS.fromShort sbs) baseOff failOff

-- ---------------------------------------------------------------------------
-- String convenience backend (encodes to UTF-8 ByteString once at entry)
-- ---------------------------------------------------------------------------

{-# INLINE withStringBuf #-}
withStringBuf :: String -> (ByteString -> Addr# -> Int# -> Int# -> r) -> r
withStringBuf str k =
  let !bs = TE.encodeUtf8 (T.pack str)
   in withBSBuf bs (k bs)

{-# INLINE sliceStringFromBS #-}
sliceStringFromBS :: ByteString -> Int# -> Int# -> String
sliceStringFromBS bs start# end# =
  T.unpack (TE.decodeUtf8With TEE.lenientDecode (sliceBS bs start# end#))

{-# NOINLINE coldErrorString #-}
coldErrorString :: String -> ByteString -> Int -> Int -> Int -> IM.IntMap [ErrorItem] -> ParseError
coldErrorString = coldErrorBS

{-# NOINLINE coldTrailingErrorString #-}
coldTrailingErrorString :: String -> ByteString -> Int -> Int -> ParseError
coldTrailingErrorString = coldTrailingErrorBS

-- ---------------------------------------------------------------------------
-- Error table helper
-- ---------------------------------------------------------------------------

{-# NOINLINE buildErrorTable #-}
buildErrorTable :: [(Int, [ErrorItem])] -> IM.IntMap [ErrorItem]
buildErrorTable = IM.fromList
