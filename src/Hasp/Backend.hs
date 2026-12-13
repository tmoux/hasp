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
import GHC.Exts (Int (..), Int#, RuntimeRep, TYPE)
import Hasp.Error (ErrorItem, ParseError)
import Hasp.Runtime
import Language.Haskell.TH (Code, Q)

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
    , backendColdError = \srcName owner baseOff failOff errId errTbl ->
        [||coldErrorString $$srcName $$owner (I# $$baseOff) (I# $$failOff) (I# $$errId) $$errTbl||]
    , backendColdTrailingError = \srcName owner baseOff failOff ->
        [||coldTrailingErrorString $$srcName $$owner (I# $$baseOff) (I# $$failOff)||]
    }
