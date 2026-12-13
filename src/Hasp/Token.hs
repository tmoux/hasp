module Hasp.Token (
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
import Data.Some (Some (..), mapSome, mkSome, withSome)
import Data.Type.Equality ((:~:) (..))
import Language.Haskell.TH (Dec, Name, Q)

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
