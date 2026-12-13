{-# LANGUAGE MagicHash #-}
{-# LANGUAGE PolyKinds #-}
{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE UnboxedTuples #-}

module Hasp.Backend (
  InputBackend (..),
  HasInputBackend (..),
  byteStringBackend,
  textBackend,
  shortByteStringBackend,
  stringBackend,
) where

import Data.ByteString (ByteString)
import Data.ByteString.Short (ShortByteString)
import qualified Data.IntMap.Strict as IM
import Data.Kind (Type)
import Data.Text (Text)
import Data.Word (Word8)
import GHC.Exts (Addr#, ByteArray#, Int (..), Int#, RuntimeRep, TYPE, Word#)
import Hasp.Error (ErrorItem, ParseError)
import Hasp.Runtime
import Language.Haskell.TH (Code, Exp (..), Lit (..), Q, unsafeCodeCoerce)

{- | Stage-1 (compile-time) typed buffer abstraction using levity-polymorphic
'Code' @Q@.

Every backend method is fully type-checked at library compile time (including
unlifted @Addr#@ / @ByteArray#@ buffers and unboxed @Int#@ offsets), with zero
untyped 'Language.Haskell.TH.Exp' manipulation and zero runtime dispatch.
-}
data InputBackend (s :: Type) where
  InputBackend ::
    forall s (owner :: Type) (rep :: RuntimeRep) (buf :: TYPE rep).
    { backendName :: !String
    , -- | Unpack @input@ into @(sliceOwner, buf, baseStart#, end#)@ and run a continuation.
      backendWithBuf ::
        forall r.
        Code Q s ->
        (Code Q owner -> Code Q buf -> Code Q Int# -> Code Q Int# -> Code Q r) ->
        Code Q r
    , -- | Read a byte at @idx# :: Int#@ as an unboxed @Int#@ in @0..255@.
      backendReadByte :: Code Q buf -> Code Q Int# -> Code Q Int#
    , -- | Extract a slice of type @s@ from @(sliceOwner, start#, end#)@.
      backendSlice :: Code Q owner -> Code Q Int# -> Code Q Int# -> Code Q s
    , -- | Extract the remaining tail of type @s@ from @(sliceOwner, pos#, end#)@.
      backendDrop :: Code Q owner -> Code Q Int# -> Code Q Int# -> Code Q s
    , -- | Parse ASCII base-10 'Int' directly from @(buf, start#, end#)@ without slicing.
      backendParseInt :: Code Q buf -> Code Q Int# -> Code Q Int# -> Code Q Int
    , -- | Single-pass unsigned ASCII base-10 scanner: @(buf, initAcc#, i#, end#) -> (# val#, endPos# #)@.
      backendScanUInt :: Code Q buf -> Code Q Int# -> Code Q Int# -> Code Q Int# -> Code Q (# Int#, Int# #)
    , -- | 64-bit SWAR stop-byte scanner for 1..4 stop bytes: @(buf, i#, end#, stops) -> nextPos#@.
      backendScanUntil :: Code Q buf -> Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#
    , -- | Optional SIMD @vpshufb@ scanner for positive ASCII character-class self-loops
      -- given a 16-byte low-nibble bitmask table: @(buf, i#, end#, lo16) -> nextPos#@.
      backendScanWhileAsciiLut :: Maybe (Code Q buf -> Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#)
    , -- | Multi-byte fixed literal match for 2..8 bytes: @(buf, i#, end#, bytes) -> 1# | 0#@.
      backendMatchLit :: Code Q buf -> Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#
    , -- | Cold 'ParseError' constructor.
      backendColdError ::
        Code Q String ->
        Code Q owner ->
        Code Q Int# ->
        Code Q Int# ->
        Code Q Int# ->
        Code Q (IM.IntMap [ErrorItem]) ->
        Code Q ParseError
    , -- | Cold trailing-input 'ParseError' constructor.
      backendColdTrailingError ::
        Code Q String ->
        Code Q owner ->
        Code Q Int# ->
        Code Q Int# ->
        Code Q ParseError
    } ->
    InputBackend s

-- | Stage-1 typeclass resolved at Template Haskell splice time to select
-- the zero-overhead unboxed backend for input type @s@.
class HasInputBackend (s :: Type) where
  inputBackend :: InputBackend s

instance HasInputBackend ByteString where
  inputBackend = byteStringBackend

instance HasInputBackend Text where
  inputBackend = textBackend

instance HasInputBackend ShortByteString where
  inputBackend = shortByteStringBackend

instance HasInputBackend String where
  inputBackend = stringBackend

byteStringBackend :: InputBackend ByteString
byteStringBackend =
  InputBackend
    { backendName = "ByteString"
    , backendWithBuf = \inp k ->
        [||
        let _owner = $$inp
         in withBSBuf _owner (\_buf _start0 _end -> $$(k [||_owner||] [||_buf||] [||_start0||] [||_end||]))
        ||]
    , backendReadByte = \buf idx -> [||readByteAddr# $$buf $$idx||]
    , backendSlice = \owner s e -> [||sliceBS $$owner $$s $$e||]
    , backendDrop = \owner pos end -> [||sliceBS $$owner $$pos $$end||]
    , backendParseInt = \buf s e -> [||parseIntAddr $$buf $$s $$e||]
    , backendScanUInt = \buf acc i end -> [||scanUIntAddr# $$buf $$acc $$i $$end||]
    , backendScanUntil = emitScanUntilAddr
    , backendScanWhileAsciiLut = Just emitScanWhileAsciiLutAddr
    , backendMatchLit = emitMatchLitAddr
    , backendColdError = \srcName owner baseOff failOff errId errTbl ->
        [||coldErrorBS $$srcName $$owner (I# $$baseOff) (I# $$failOff) (I# $$errId) $$errTbl||]
    , backendColdTrailingError = \srcName owner baseOff failOff ->
        [||coldTrailingErrorBS $$srcName $$owner (I# $$baseOff) (I# $$failOff)||]
    }

textBackend :: InputBackend Text
textBackend =
  InputBackend
    { backendName = "Text"
    , backendWithBuf = \inp k ->
        [||
        let _owner = $$inp
         in withTextBuf _owner (\_buf _start0 _end -> $$(k [||_owner||] [||_buf||] [||_start0||] [||_end||]))
        ||]
    , backendReadByte = \buf idx -> [||readByteArray# $$buf $$idx||]
    , backendSlice = \owner s e -> [||sliceText $$owner $$s $$e||]
    , backendDrop = \owner pos end -> [||sliceText $$owner $$pos $$end||]
    , backendParseInt = \buf s e -> [||parseIntByteArray $$buf $$s $$e||]
    , backendScanUInt = \buf acc i end -> [||scanUIntByteArray# $$buf $$acc $$i $$end||]
    , backendScanUntil = emitScanUntilByteArray
    , backendScanWhileAsciiLut = Nothing
    , backendMatchLit = emitMatchLitByteArray
    , backendColdError = \srcName owner baseOff failOff errId errTbl ->
        [||coldErrorText $$srcName $$owner (I# $$baseOff) (I# $$failOff) (I# $$errId) $$errTbl||]
    , backendColdTrailingError = \srcName owner baseOff failOff ->
        [||coldTrailingErrorText $$srcName $$owner (I# $$baseOff) (I# $$failOff)||]
    }

shortByteStringBackend :: InputBackend ShortByteString
shortByteStringBackend =
  InputBackend
    { backendName = "ShortByteString"
    , backendWithBuf = \inp k ->
        [||
        let _owner = $$inp
         in withSBSBuf _owner (\_buf _start0 _end -> $$(k [||_owner||] [||_buf||] [||_start0||] [||_end||]))
        ||]
    , backendReadByte = \buf idx -> [||readByteArray# $$buf $$idx||]
    , backendSlice = \owner s e -> [||sliceSBS $$owner $$s $$e||]
    , backendDrop = \owner pos end -> [||sliceSBS $$owner $$pos $$end||]
    , backendParseInt = \buf s e -> [||parseIntByteArray $$buf $$s $$e||]
    , backendScanUInt = \buf acc i end -> [||scanUIntByteArray# $$buf $$acc $$i $$end||]
    , backendScanUntil = emitScanUntilByteArray
    , backendScanWhileAsciiLut = Nothing
    , backendMatchLit = emitMatchLitByteArray
    , backendColdError = \srcName owner baseOff failOff errId errTbl ->
        [||coldErrorSBS $$srcName $$owner (I# $$baseOff) (I# $$failOff) (I# $$errId) $$errTbl||]
    , backendColdTrailingError = \srcName owner baseOff failOff ->
        [||coldTrailingErrorSBS $$srcName $$owner (I# $$baseOff) (I# $$failOff)||]
    }

stringBackend :: InputBackend String
stringBackend =
  InputBackend
    { backendName = "String"
    , backendWithBuf = \inp k ->
        [||
        withStringBuf $$inp (\_owner _buf _start0 _end -> $$(k [||_owner||] [||_buf||] [||_start0||] [||_end||]))
        ||]
    , backendReadByte = \buf idx -> [||readByteAddr# $$buf $$idx||]
    , backendSlice = \owner s e -> [||sliceStringFromBS $$owner $$s $$e||]
    , backendDrop = \owner pos end -> [||sliceStringFromBS $$owner $$pos $$end||]
    , backendParseInt = \buf s e -> [||parseIntAddr $$buf $$s $$e||]
    , backendScanUInt = \buf acc i end -> [||scanUIntAddr# $$buf $$acc $$i $$end||]
    , backendScanUntil = emitScanUntilAddr
    , backendScanWhileAsciiLut = Just emitScanWhileAsciiLutAddr
    , backendMatchLit = emitMatchLitAddr
    , backendColdError = \srcName owner baseOff failOff errId errTbl ->
        [||coldErrorString $$srcName $$owner (I# $$baseOff) (I# $$failOff) (I# $$errId) $$errTbl||]
    , backendColdTrailingError = \srcName owner baseOff failOff ->
        [||coldTrailingErrorString $$srcName $$owner (I# $$baseOff) (I# $$failOff)||]
    }

word8PrimCode :: Word8 -> Code Q Int#
word8PrimCode w = unsafeCodeCoerce (pure (LitE (IntPrimL (fromIntegral w))))

packLE :: [Word8] -> Code Q Word#
packLE bs = unsafeCodeCoerce (pure (LitE (WordPrimL (foldr (\b acc -> acc * 256 + fromIntegral b) 0 bs))))

intLitCode :: Int -> Code Q Int#
intLitCode n = unsafeCodeCoerce (pure (LitE (IntPrimL (fromIntegral n))))

emitScanWhileAsciiLutAddr :: Code Q Addr# -> Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#
emitScanWhileAsciiLutAddr buf i end lo16 =
  let lo16Addr :: Code Q Addr#
      lo16Addr = unsafeCodeCoerce (pure (LitE (StringPrimL lo16)))
   in [||scanWhileAsciiLutAddr# $$buf $$i $$end $$lo16Addr||]

emitScanUntilAddr :: Code Q Addr# -> Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#
emitScanUntilAddr buf i end = \case
  [c1] -> [||scanUntil1Addr# $$buf $$i $$end $$(word8PrimCode c1)||]
  [c1, c2] -> [||scanUntil2Addr# $$buf $$i $$end $$(word8PrimCode c1) $$(word8PrimCode c2)||]
  [c1, c2, c3] -> [||scanUntil3Addr# $$buf $$i $$end $$(word8PrimCode c1) $$(word8PrimCode c2) $$(word8PrimCode c3)||]
  [c1, c2, c3, c4] ->
    [||scanUntil4Addr# $$buf $$i $$end $$(word8PrimCode c1) $$(word8PrimCode c2) $$(word8PrimCode c3) $$(word8PrimCode c4)||]
  _ -> error "Hasp.Backend.emitScanUntilAddr: expected 1..4 stop bytes"

emitScanUntilByteArray :: Code Q ByteArray# -> Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#
emitScanUntilByteArray buf i end = \case
  [c1] -> [||scanUntil1ByteArray# $$buf $$i $$end $$(word8PrimCode c1)||]
  [c1, c2] -> [||scanUntil2ByteArray# $$buf $$i $$end $$(word8PrimCode c1) $$(word8PrimCode c2)||]
  [c1, c2, c3] -> [||scanUntil3ByteArray# $$buf $$i $$end $$(word8PrimCode c1) $$(word8PrimCode c2) $$(word8PrimCode c3)||]
  [c1, c2, c3, c4] ->
    [||scanUntil4ByteArray# $$buf $$i $$end $$(word8PrimCode c1) $$(word8PrimCode c2) $$(word8PrimCode c3) $$(word8PrimCode c4)||]
  _ -> error "Hasp.Backend.emitScanUntilByteArray: expected 1..4 stop bytes"

emitMatchLitAddr :: Code Q Addr# -> Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#
emitMatchLitAddr buf i end bs = case bs of
  [_, _] -> [||matchLit2Addr# $$buf $$i $$end $$(packLE bs)||]
  [b0, b1, b2] -> [||matchLit3Addr# $$buf $$i $$end $$(packLE [b0, b1]) $$(packLE [b1, b2])||]
  [_, _, _, _] -> [||matchLit4Addr# $$buf $$i $$end $$(packLE bs)||]
  _ | len >= 5 && len <= 8 ->
      let off2 = len - 4
          w0 = packLE (take 4 bs)
          w1 = packLE (drop off2 bs)
       in [||matchLitOverlap4Addr# $$buf $$i $$end $$(intLitCode len) $$(intLitCode off2) $$w0 $$w1||]
    | otherwise -> error "Hasp.Backend.emitMatchLitAddr: expected 2..8 bytes"
 where
  len = length bs

emitMatchLitByteArray :: Code Q ByteArray# -> Code Q Int# -> Code Q Int# -> [Word8] -> Code Q Int#
emitMatchLitByteArray buf i end bs = case bs of
  [_, _] -> [||matchLit2ByteArray# $$buf $$i $$end $$(packLE bs)||]
  [b0, b1, b2] -> [||matchLit3ByteArray# $$buf $$i $$end $$(packLE [b0, b1]) $$(packLE [b1, b2])||]
  [_, _, _, _] -> [||matchLit4ByteArray# $$buf $$i $$end $$(packLE bs)||]
  _ | len >= 5 && len <= 8 ->
      let off2 = len - 4
          w0 = packLE (take 4 bs)
          w1 = packLE (drop off2 bs)
       in [||matchLitOverlap4ByteArray# $$buf $$i $$end $$(intLitCode len) $$(intLitCode off2) $$w0 $$w1||]
    | otherwise -> error "Hasp.Backend.emitMatchLitByteArray: expected 2..8 bytes"
 where
  len = length bs
