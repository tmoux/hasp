{-# LANGUAGE OverloadedStrings #-}

module ErrorTests where

import qualified Data.ByteString as BS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Hasp.Error
import Test.Tasty
import Test.Tasty.HUnit

test_errors :: TestTree
test_errors =
  testGroup
    "Error reporting tests"
    [ testCase "computeSourcePos on empty input" $
        computeSourcePos "test.txt" "" 0 @?= SourcePos "test.txt" 1 1
    , testCase "computeSourcePos across multiple lines" $ do
        let src = "abc\ndef\nghi"
        computeSourcePos "f" src 0 @?= SourcePos "f" 1 1
        computeSourcePos "f" src 2 @?= SourcePos "f" 1 3
        computeSourcePos "f" src 4 @?= SourcePos "f" 2 1
        computeSourcePos "f" src 6 @?= SourcePos "f" 2 3
        computeSourcePos "f" src 8 @?= SourcePos "f" 3 1
    , testCase "computeSourcePos counts UTF-8 codepoints for columns" $ do
        -- "λx\né!" -> 'λ' is 2 bytes (0..1), 'x' is byte 2 (col 2), '\n' is byte 3,
        -- 'é' is 2 bytes (4..5, col 1), '!' is byte 6 (col 2).
        let src = TE.encodeUtf8 (T.pack "λx\né!")
        computeSourcePos "u" src 0 @?= SourcePos "u" 1 1
        computeSourcePos "u" src 2 @?= SourcePos "u" 1 2
        computeSourcePos "u" src 4 @?= SourcePos "u" 2 1
        computeSourcePos "u" src 6 @?= SourcePos "u" 2 2
    , testCase "computeSourcePos clamps out-of-range offsets" $ do
        computeSourcePos "f" "ab" (-5) @?= SourcePos "f" 1 1
        computeSourcePos "f" "ab" 999 @?= SourcePos "f" 1 3
    , testCase "prettyParseError formats megaparsec-style snippet" $ do
        let src = "{\n  \"count\": [1, }\n}"
            -- offset of '}' on line 2: "{\n" (2) + "  \"count\": [1, " (15) = 17
            err =
              makeParseError
                "input.json"
                src
                17
                (Just (UnexpectedByte (fromIntegral (fromEnum '}'))))
                [LabelItem "value", TokenItem "']'"]
            rendered = prettyParseError src err
            expected =
              unlines
                [ "input.json:2:16:"
                , "  |"
                , "2 |   \"count\": [1, }"
                , "  |                ^"
                , "unexpected '}'"
                , "expecting value or ']'"
                ]
        rendered @?= expected
    , testCase "prettyParseError handles EOF and 3+ expected items" $ do
        let src = "(a b"
            err =
              makeParseError
                ""
                src
                (BS.length src)
                (Just EndOfInput)
                [LabelItem "atom", TokenItem "'('", TokenItem "')'"]
            rendered = prettyParseError src err
            expected =
              unlines
                [ "<input>:1:5:"
                , "  |"
                , "1 | (a b"
                , "  |     ^"
                , "unexpected end of input"
                , "expecting atom, '(', or ')'"
                ]
        rendered @?= expected
    , testCase "prettyParseError horizontally windows very long single-line inputs" $ do
        let src = BS.replicate 200 97 <> BS.singleton 33 <> BS.replicate 50 98
            err = makeParseError "long.txt" src 200 (Just (UnexpectedByte 33)) [TokenItem "'a'"]
            rendered = prettyParseError src err
            ls = lines rendered
        -- Snippet line should be bounded with ellipsis and caret aligned under '!'
        case ls of
          (_ : _ : snippetLine : caretLine : _) -> do
            assertBool ("expected compact windowed line, got length " <> show (length snippetLine)) (length snippetLine < 140)
            assertBool "expected leading ellipsis" ("..." `elem` [take 3 (drop 4 snippetLine)])
            let caretIdx = length (takeWhile (/= '^') caretLine)
            (snippetLine !! caretIdx) @?= '!'
          _ -> assertFailure ("unexpected rendered error:\n" <> rendered)
    ]
