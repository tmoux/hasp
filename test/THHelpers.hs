{-# LANGUAGE TemplateHaskellQuotes #-}

module THHelpers (expectSpliceError) where

import Language.Haskell.TH (Code (..), Q, examineCode, recover)

-- | Runs a typed Template Haskell splice and yields 'True' if it fails in 'Q'
-- (i.e. would cause a compile-time error), or 'False' if it succeeds.
expectSpliceError :: Code Q a -> Code Q Bool
expectSpliceError c = Code $ do
  didFail <- recover (pure True) (examineCode c >> pure False)
  examineCode $ if didFail then [||True||] else [||False||]
