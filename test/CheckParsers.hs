{-# LANGUAGE TemplateHaskell #-}

module CheckParsers where

import Hasp.Char
import Hasp.Examples.Parsers
import Hasp.Hoas
import Hasp.TH
import THHelpers (expectSpliceError)
import Test.Tasty
import Test.Tasty.HUnit

checkLetter :: Checked (Hoas CharTag Char)
checkLetter = $$(checkParser letter)

test_thChecking :: TestTree
test_thChecking =
  testGroup
    "Template Haskell checkParser tests"
    [ testCase "accepts valid parser (letter)" $
        $$(expectSpliceError (checkParser letter)) @?= False
    , testCase "rejects bad fixpoint at compile time" $
        $$(expectSpliceError (checkParser hBadFixpoint)) @?= True
    , testCase "rejects bad disjunction at compile time" $
        $$(expectSpliceError (checkParser hBadDisj)) @?= True
    ]
