{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

module Hasp.TH (
  Checked,
  checkParser,
) where

import Control.Monad.Except (runExcept)
import Hasp.Hoas (Hoas, toTerm)
import Hasp.Token (GCompare, GShow)
import Hasp.Typecheck (prettyTypeError, typecheck)
import Language.Haskell.TH (Code (..), Q)

-- | Witness that a grammar has passed static typechecking at compile time.
data Checked a = Checked

checkParser ::
  forall arr t a.
  (GShow t, GCompare t) =>
  Hoas arr t a ->
  Code Q (Checked (Hoas arr t a))
checkParser p = case runExcept $ (typecheck . toTerm) p of
  Left err -> Code $ fail (prettyTypeError err)
  Right _ -> [||Checked||]
