{-# LANGUAGE TemplateHaskell #-}

module CheckParsers where

import Hasp.Char
import Hasp.Examples.Parsers
import Hasp.Hoas
import Hasp.TH
import THHelpers (expectSpliceError)
import Test.Tasty
import Test.Tasty.HUnit

checkLetter :: Checked (UnstagedGrammar CharTag Char)
checkLetter = $$(checkParser letter)

checkStagedDyck :: Checked (StagedGrammar CharTag Int)
checkStagedDyck = $$(checkParser stagedDyck)

test_thChecking :: TestTree
test_thChecking =
  testGroup
    "Template Haskell checkParser tests"
    [ testCase "accepts valid unstaged parser (letter)" $
        $$(expectSpliceError (checkParser letter)) @?= False
    , testCase "accepts valid staged parser (stagedDyck applicative)" $
        $$(expectSpliceError (checkParser stagedDyck)) @?= False
    , testCase "accepts valid staged parser (stagedDyck monoidal)" $
        $$(expectSpliceError (checkParser stagedDyckMonoidal)) @?= False
    , testCase "rejects bad fixpoint at compile time" $
        $$(expectSpliceError (checkParser hBadFixpoint)) @?= True
    , testCase "rejects left-recursive fix with bot at compile time" $
        $$(expectSpliceError (checkParser hBadFixBot)) @?= True
    , testCase "rejects bad disjunction at compile time" $
        $$(expectSpliceError (checkParser hBadDisj)) @?= True
    , testCase "rejects nullable seq at compile time" $
        $$(expectSpliceError (checkParser hBadSeqNullable)) @?= True
    , testCase "rejects nullable star/FoldL at compile time" $
        $$(expectSpliceError (checkParser hBadStarNullable)) @?= True
    , testCase "rejects staged bad fixpoint at compile time" $
        $$(expectSpliceError (checkParser stagedBadFixpoint)) @?= True
    , testCase "rejects staged nullable FoldL at compile time" $
        $$(expectSpliceError (checkParser stagedBadStar)) @?= True
    ]
