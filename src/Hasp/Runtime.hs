{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedSums #-}
{-# LANGUAGE UnboxedTuples #-}

module Hasp.Runtime (
  -- * Unboxed parser result type
  ParseRes#,

  -- * ByteString buffer primitives
  withBSBuf,
  readByteAddr#,
  sliceBS,
  parseIntAddr,
  scanUIntAddr#,
  coldErrorBS,
  coldTrailingErrorBS,

  -- * Text (UTF-8 ByteArray#) buffer primitives
  withTextBuf,
  readByteArray#,
  sliceText,
  parseIntByteArray,
  scanUIntByteArray#,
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
  indexWord8Array#,
  indexWord8OffAddr#,
  int2Word#,
  leWord#,
  minusWord#,
  runRW#,
  sizeofByteArray#,
  touch#,
  word2Int#,
  word8ToWord#,
  (*#),
  (+#),
  (-#),
  (==#),
  (>=#),
 )
import GHC.ForeignPtr (ForeignPtr (..), plusForeignPtr)
import Hasp.Error (ErrorItem (..), ParseError, makeParseError)

-- ---------------------------------------------------------------------------
-- Unboxed parser result type
-- ---------------------------------------------------------------------------

-- | Zero-allocation unboxed result returned by generated fused parser workers:
-- @(# (# failOffset#, errorSiteId# #) | (# value, nextOffset# #) #)@.
type ParseRes# a = (# (# Int#, Int# #) | (# a, Int# #) #)

-- ---------------------------------------------------------------------------
-- Unboxed arithmetic / dispatch helpers (always inlined)
-- ---------------------------------------------------------------------------

{-# INLINE inRange# #-}
inRange# :: Int# -> Int# -> Int# -> Int#
inRange# b# lo# hi# =
  leWord# (minusWord# (int2Word# b#) (int2Word# lo#)) (int2Word# (hi# -# lo#))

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
scanUIntAddr# addr# acc0# i0# end# = go acc0# i0#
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
scanUIntByteArray# ba# acc0# i0# end# = go acc0# i0#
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
