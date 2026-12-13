{-# LANGUAGE AllowAmbiguousTypes #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}

{-# HLINT ignore "Redundant bracket" #-}

module ParsingTests where

import Hasp.Char
import Hasp.Examples.Parsers
import Hasp.Stream
import Hasp.Token (GCompare, GShow)
import Hasp.Unstaged
import Test.Tasty
import Test.Tasty.HUnit

checkParser ::
  (Stream s t, Show s, Eq s, Show a, Eq a, GShow t, GCompare t) =>
  UnstagedGrammar t a ->
  s ->
  a ->
  s ->
  Assertion
checkParser parser input output rest =
  let p = makeParser parser
   in parse p input @?= Just (output, rest)

checkFails ::
  (Stream s t, Show s, Eq s, Show a, Eq a, GShow t, GCompare t) =>
  UnstagedGrammar t a ->
  s ->
  Assertion
checkFails parser input =
  parse (makeParser parser) input @?= Nothing

test_parsing :: TestTree
test_parsing =
  testGroup
    "Parsing tests"
    [ testCase "eps" $ checkParser hEps "abc" () "abc"
    , testCase "parens" $ checkParser hParens "(c)" 'c' ""
    , testCase "word" $ checkParser word "abcd abc" "abcd" " abc"
    , testCase "alt" $ checkParser hAlt "cdc abc" 'c' "dc abc"
    , testCase "star parens" $ checkParser hStarParen "(c)(c)(c)[]" "ccc" "[]"
    , testCase "sexp" $ checkParser sexp "(abc)" (SSeq [Sym 'a', Sym 'b', Sym 'c']) ""
    , testCase "sexp 2" $ checkParser sexp "(a(b(f)c))" (SSeq [Sym 'a', SSeq [Sym 'b', SSeq [Sym 'f'], Sym 'c']]) ""
    , testCase "sexp char" $ checkParser hSexpChar "(abc)deef" (SSeq [Sym 'a', Sym 'b', Sym 'c'], 'd') "eef"
    , testCase "multi sexp" $
        checkParser
          hMultiSexp
          "(abc)()(c)d"
          [ SSeq [Sym 'a', Sym 'b', Sym 'c']
          , SSeq []
          , SSeq [Sym 'c']
          , Sym 'd'
          ]
          ""
    , testCase "dyck 1" $ checkParser hDyck "()((()))(()())" 7 ""
    , testCase "dyck 2" $ checkParser hDyck "(((())))()()()()" 8 ""
    , testCase "dyck 3" $ checkParser hDyck "(())()()" 4 ""
    , testCase "option 1" $ checkParser (option $ char 'c') "c" (Just 'c') ""
    , testCase "option 2" $ checkParser (option $ letter <* char 'c') "ac" (Just 'a') ""
    , testCase "option 3" $ checkParser (option $ letter <* char 'c') "3c" Nothing "3c"
    , testCase "adds chainr" $ checkParser hAddsR "3+5+9" ((C 3) :+: ((C 5) :+: (C 9))) ""
    , testCase "adds chainl" $ checkParser hAddsL "3+5+9" (((C 3) :+: (C 5)) :+: (C 9)) ""
    , testCase "mutual fix2 empty" $ checkParser hMutualEvenOdd "" 0 ""
    , testCase "mutual fix2 ababab" $ checkParser hMutualEvenOdd "ababab!" 6 "!"
    , testCase "mutual fix2 fails on odd" $ checkFails hMutualEvenOdd "aba"
    , testCase "fix3 cycle" $
        let (pA, _, _) =
              fix3 $ \a b c ->
                ( eps 0 <|> ((+ 1) <$ char 'a' <*> b)
                , (+ 1) <$ char 'b' <*> c
                , (+ 1) <$ char 'c' <*> a
                )
         in checkParser pA "abcabc!" (6 :: Int) "!"
    , testCase "share some" $ checkParser hSharedSome "(a)(b)(c)!" "abc" "!"
    , testCase "countMany (FoldL)" $ checkParser hCountLetters "hello123" 5 "123"
    , testCase "manyFoldLU sum digits" $ checkParser hSumDigits "12345!" 15 "!"
    , testCase "skipMany" $ checkParser (skipMany (char 'x')) "xxx!" () "!"
    , testCase "skipSome" $ checkParser (skipSome (char 'x')) "xxx!" () "!"
    , testCase "skipSome fails on empty" $ checkFails (skipSome (char 'x')) "!"
    , testCase "sepByFoldLU" $
        checkParser (sepByFoldLU (+) 0 digit (char ',')) "1,2,3,4!" 10 "!"
    , testCase "sepByFoldLU empty" $
        checkParser (sepByFoldLU (+) 0 digit (char ',')) "!" 0 "!"
    , testCase "label transparent to parsing" $
        checkParser (hAddsL <?> "addition") "1+2" (C 1 :+: C 2) ""
    ]
