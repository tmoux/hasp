{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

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
import Data.Kind (Type)
import Data.Text (Text)
import GHC.Exts (Int (..))
import Hasp.Runtime
import Language.Haskell.TH (Body (..), Dec (..), Exp (..), Name, Pat (..))

{- | Stage-1 (compile-time) buffer abstraction.
Each method generates Template Haskell 'Exp' syntax operating directly on
unboxed registers (@Addr#@ or @ByteArray#@ + @Int#@ offsets), achieving
generic input support with zero runtime dispatch or boxing overhead.
-}
data InputBackend (s :: Type) = InputBackend
  { backendName :: !String
  , -- | Unpack @origInputName@ into @(sliceOwnerName, bufName, startName, endName)@
    -- and execute @bodyExp@.
    backendWithBuf :: Name -> Name -> Name -> Name -> Name -> Exp -> Exp
  , -- | Read a byte at @idxExp :: Int#@ as an unboxed @Int#@ in @0..255@.
    backendReadByte :: Name -> Exp -> Exp
  , -- | Extract a slice of type @s@ from @(sliceOwnerName, startExp, endExp)@.
    backendSlice :: Name -> Exp -> Exp -> Exp
  , -- | Extract remaining tail from @(sliceOwnerName, posExp, endExp)@.
    backendDrop :: Name -> Exp -> Exp -> Exp
  , -- | Parse ASCII base-10 'Int' directly from @(bufName, startExp, endExp)@ without slicing.
    backendParseInt :: Name -> Exp -> Exp -> Exp
  , -- | Cold error constructor: @(srcNameExp, sliceOwnerName, baseStartExp, failOffExp, errIdExp, errTableExp)@.
    backendColdError :: Exp -> Name -> Exp -> Exp -> Exp -> Exp -> Exp
  , -- | Cold trailing-input error constructor: @(srcNameExp, sliceOwnerName, baseStartExp, failOffExp)@.
    backendColdTrailingError :: Exp -> Name -> Exp -> Exp -> Exp
  }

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

app :: Exp -> [Exp] -> Exp
app = foldl AppE

boxInt :: Exp -> Exp
boxInt e = AppE (ConE 'I#) e

byteStringBackend :: InputBackend ByteString
byteStringBackend =
  InputBackend
    { backendName = "ByteString"
    , backendWithBuf = \inp owner buf start end body ->
        LetE
          [ValD (VarP owner) (NormalB (VarE inp)) []]
          ( app
              (VarE 'withBSBuf)
              [ VarE inp
              , LamE [VarP buf, VarP start, VarP end] body
              ]
          )
    , backendReadByte = \buf idx -> app (VarE 'readByteAddr#) [VarE buf, idx]
    , backendSlice = \owner s e -> app (VarE 'sliceBS) [VarE owner, s, e]
    , backendDrop = \owner pos end -> app (VarE 'sliceBS) [VarE owner, pos, end]
    , backendParseInt = \buf s e -> app (VarE 'parseIntAddr) [VarE buf, s, e]
    , backendColdError = \srcName owner baseOff failOff errId errTbl ->
        app (VarE 'coldErrorBS) [srcName, VarE owner, boxInt baseOff, boxInt failOff, boxInt errId, errTbl]
    , backendColdTrailingError = \srcName owner baseOff failOff ->
        app (VarE 'coldTrailingErrorBS) [srcName, VarE owner, boxInt baseOff, boxInt failOff]
    }

textBackend :: InputBackend Text
textBackend =
  InputBackend
    { backendName = "Text"
    , backendWithBuf = \inp owner buf start end body ->
        LetE
          [ValD (VarP owner) (NormalB (VarE inp)) []]
          ( app
              (VarE 'withTextBuf)
              [ VarE inp
              , LamE [VarP buf, VarP start, VarP end] body
              ]
          )
    , backendReadByte = \buf idx -> app (VarE 'readByteArray#) [VarE buf, idx]
    , backendSlice = \owner s e -> app (VarE 'sliceText) [VarE owner, s, e]
    , backendDrop = \owner pos end -> app (VarE 'sliceText) [VarE owner, pos, end]
    , backendParseInt = \buf s e -> app (VarE 'parseIntByteArray) [VarE buf, s, e]
    , backendColdError = \srcName owner baseOff failOff errId errTbl ->
        app (VarE 'coldErrorText) [srcName, VarE owner, boxInt baseOff, boxInt failOff, boxInt errId, errTbl]
    , backendColdTrailingError = \srcName owner baseOff failOff ->
        app (VarE 'coldTrailingErrorText) [srcName, VarE owner, boxInt baseOff, boxInt failOff]
    }

shortByteStringBackend :: InputBackend ShortByteString
shortByteStringBackend =
  InputBackend
    { backendName = "ShortByteString"
    , backendWithBuf = \inp owner buf start end body ->
        LetE
          [ValD (VarP owner) (NormalB (VarE inp)) []]
          ( app
              (VarE 'withSBSBuf)
              [ VarE inp
              , LamE [VarP buf, VarP start, VarP end] body
              ]
          )
    , backendReadByte = \buf idx -> app (VarE 'readByteArray#) [VarE buf, idx]
    , backendSlice = \owner s e -> app (VarE 'sliceSBS) [VarE owner, s, e]
    , backendDrop = \owner pos end -> app (VarE 'sliceSBS) [VarE owner, pos, end]
    , backendParseInt = \buf s e -> app (VarE 'parseIntByteArray) [VarE buf, s, e]
    , backendColdError = \srcName owner baseOff failOff errId errTbl ->
        app (VarE 'coldErrorSBS) [srcName, VarE owner, boxInt baseOff, boxInt failOff, boxInt errId, errTbl]
    , backendColdTrailingError = \srcName owner baseOff failOff ->
        app (VarE 'coldTrailingErrorSBS) [srcName, VarE owner, boxInt baseOff, boxInt failOff]
    }

stringBackend :: InputBackend String
stringBackend =
  InputBackend
    { backendName = "String"
    , backendWithBuf = \inp owner buf start end body ->
        app
          (VarE 'withStringBuf)
          [ VarE inp
          , LamE [VarP owner, VarP buf, VarP start, VarP end] body
          ]
    , backendReadByte = \buf idx -> app (VarE 'readByteAddr#) [VarE buf, idx]
    , backendSlice = \owner s e -> app (VarE 'sliceStringFromBS) [VarE owner, s, e]
    , backendDrop = \owner pos end -> app (VarE 'sliceStringFromBS) [VarE owner, pos, end]
    , backendParseInt = \buf s e -> app (VarE 'parseIntAddr) [VarE buf, s, e]
    , backendColdError = \srcName owner baseOff failOff errId errTbl ->
        app (VarE 'coldErrorString) [srcName, VarE owner, boxInt baseOff, boxInt failOff, boxInt errId, errTbl]
    , backendColdTrailingError = \srcName owner baseOff failOff ->
        app (VarE 'coldTrailingErrorString) [srcName, VarE owner, boxInt baseOff, boxInt failOff]
    }
