module Hasp.Token (
  -- * Plain (non-GADT) unit-valued token adapter
  UnitTok (..),

  -- * Token derivation helper
  deriveToken,
  showToken,

  -- * Re-exports for GADT token tags
  GShow (..),
  GEq (..),
  GCompare (..),
  GOrdering (..),
  Some (..),
  mkSome,
  withSome,
  mapSome,
  (:~:) (..),
) where

import Data.GADT.Compare (GCompare (..), GEq (..), GOrdering (..))
import Data.GADT.Compare.TH (deriveGCompare, deriveGEq)
import Data.GADT.Show (GShow (..))
import Data.GADT.Show.TH (deriveGShow)
import Data.Kind (Type)
import Data.Some (Some (..), mapSome, mkSome, withSome)
import Data.Type.Equality ((:~:) (..))
import Language.Haskell.TH (Dec, Name, Q)

{- | Adapter lifting any plain Haskell token type @t@ (with @Eq@, @Ord@, @Show@)
into a unit-valued GADT token tag @UnitTok t :: Type -> Type@, eliminating
GADT declarations and @$(deriveToken ...)@ boilerplate when tokens carry no
semantic payload:

> data DyckTok = DLP | DRP
>   deriving (Eq, Ord, Show)
>
> dyckLexer :: EnumLexer ByteString DyckTok
> dyckLexer = lexer [R.char '(' L.==> L.emitEnum DLP, R.char ')' L.==> L.emitEnum DRP]
-}
data UnitTok (t :: Type) (a :: Type) where
  UnitTok :: !t -> UnitTok t ()

instance (Show t) => GShow (UnitTok t) where
  gshowsPrec p (UnitTok t) = showsPrec p t

instance (Eq t) => GEq (UnitTok t) where
  geq (UnitTok a) (UnitTok b)
    | a == b = Just Refl
    | otherwise = Nothing

instance (Ord t) => GCompare (UnitTok t) where
  gcompare (UnitTok a) (UnitTok b) = case compare a b of
    LT -> GLT
    EQ -> GEQ
    GT -> GGT

{- | Derive 'GShow', 'GEq', and 'GCompare' for a GADT token type in one line:

> data JsonTok a where
>   LBrace :: JsonTok ()
>   NumTok :: JsonTok ByteString
>
> $(deriveToken ''JsonTok)
-}
deriveToken :: Name -> Q [Dec]
deriveToken name = do
  dShow <- deriveGShow name
  dEq <- deriveGEq name
  dCmp <- deriveGCompare name
  pure (dShow <> dEq <> dCmp)

-- | Render a token tag as a human-readable string using its 'GShow' instance.
showToken :: (GShow t) => Some t -> String
showToken s = withSome s (\t -> gshowsPrec 0 t "")
