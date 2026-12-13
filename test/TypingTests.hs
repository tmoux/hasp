module TypingTests where

import Control.Monad.Except (runExcept)
import Data.List (isInfixOf)
import Data.Set (fromList)
import Hasp.Char (CharTag, char)
import Hasp.Examples.Parsers
import Hasp.Hoas (Hoas, toTerm)
import Hasp.Stream (Tag (Tag))
import Hasp.Token (GCompare, GShow, Some, mkSome)
import Hasp.Typecheck
import Hasp.Types
import Hasp.Unstaged (UnstagedGrammar, countMany, eps, fix, fix2, option, share, (<|>))
import Test.Tasty
import Test.Tasty.HUnit
import Prelude hiding (null)

checkIllTypedWith ::
  (GShow t, GCompare t) =>
  (TypeError -> Bool) ->
  String ->
  Hoas arr t a ->
  Assertion
checkIllTypedWith predErr expectedSubstr parser =
  case runExcept (snd <$> typecheck (toTerm parser)) of
    Right tp -> assertFailure ("expected type error, but got: " <> show tp)
    Left err -> do
      assertBool ("unexpected TypeError variant: " <> show err) (predErr err)
      let msg = prettyTypeError err
      assertBool
        ("expected " <> show expectedSubstr <> " in message: " <> show msg)
        (expectedSubstr `isInfixOf` msg)

checkType :: (GShow t, GCompare t) => Hoas arr t a -> Tp (Some t) -> Assertion
checkType parser tp =
  case runExcept (snd <$> typecheck (toTerm parser)) of
    Left err -> assertFailure (prettyTypeError err)
    Right t -> t @?= tp

-- | Mutually left-recursive cycle: A -> B, B -> A.
hBadMutualCycle :: UnstagedGrammar CharTag Char
hBadMutualCycle = fst $ fix2 $ \a b -> (b, a)

-- | Mutually left-recursive cycle with alternative: A -> 'a' | B, B -> 'b' | A.
hBadMutualCycleAlt :: UnstagedGrammar CharTag Char
hBadMutualCycleAlt = fst $ fix2 $ \a b -> (char 'a' <|> b, char 'b' <|> a)

-- | Unguarded variable referenced through share.
hBadShareFix :: UnstagedGrammar CharTag Char
hBadShareFix = fix $ \p -> share p $ \q -> eps 'x' <|> (q *> char 'a')

-- | Non-separable FoldL: (a b?)* where 'a' can follow if 'b' is omitted? No: (a a?)* has FLast = {a}, First = {a}.
hBadStarOverlap :: UnstagedGrammar CharTag Int
hBadStarOverlap = countMany (char 'a' *> option (char 'a'))

test_typechecking :: TestTree
test_typechecking =
  testGroup
    "Typechecking tests"
    [ testCase "bad fixpoint (UnguardedFix)" $
        checkIllTypedWith (\case UnguardedFix{} -> True; _ -> False) "unguarded" hBadFixpoint
    , testCase "bad fixpoint with bot (UnguardedFix regression)" $
        checkIllTypedWith (\case UnguardedFix{} -> True; _ -> False) "unguarded" hBadFixBot
    , testCase "bad mutual cycle (UnguardedFix)" $
        checkIllTypedWith (\case UnguardedFix{} -> True; _ -> False) "unguarded" hBadMutualCycle
    , testCase "bad mutual cycle with alt (UnguardedFix)" $
        checkIllTypedWith (\case UnguardedFix{} -> True; _ -> False) "unguarded" hBadMutualCycleAlt
    , testCase "bad unguarded share in fix (UnguardedFix)" $
        checkIllTypedWith (\case UnguardedFix{} -> True; _ -> False) "unguarded" hBadShareFix
    , testCase "bad disjunction (NotApart)" $
        checkIllTypedWith (\case NotApart _ _ False _ -> True; _ -> False) "First" hBadDisj
    , testCase "bad both-nullable disjunction (NotApart)" $
        checkIllTypedWith
          (\case NotApart _ _ True _ -> True; _ -> False)
          "both branches are nullable"
          (eps 'a' <|> eps 'b' :: UnstagedGrammar CharTag Char)
    , testCase "bad nullable seq (NotSeparable)" $
        checkIllTypedWith
          (\case NotSeparable _ _ True _ -> True; _ -> False)
          "left-hand side is nullable"
          hBadSeqNullable
    , testCase "bad nullable star/FoldL (InvalidStar)" $
        checkIllTypedWith
          (\case InvalidStar _ True _ -> True; _ -> False)
          "body is nullable"
          hBadStarNullable
    , testCase "bad FLast/First overlapping star (InvalidStar)" $
        checkIllTypedWith
          (\case InvalidStar _ False _ -> True; _ -> False)
          "FLast"
          hBadStarOverlap
    , testCase "sexp" $
        checkType
          sexp
          Tp
            { null = False
            , first = fromList $ makeSomeTag <$> "(abcdefghijklmnopqrstuvwxyz"
            , flast = fromList $ makeSomeTag <$> ""
            , guarded = True
            }
    , testCase "multisexp" $
        checkType
          hMultiSexp
          Tp
            { null = True
            , first = fromList $ makeSomeTag <$> "(abcdefghijklmnopqrstuvwxyz"
            , flast = fromList $ makeSomeTag <$> "(abcdefghijklmnopqrstuvwxyz"
            , guarded = True
            }
    , testCase "mutual even/odd" $
        checkType
          hMutualEvenOdd
          Tp
            { null = True
            , first = fromList [makeSomeTag 'a']
            , flast = fromList [makeSomeTag 'a']
            , guarded = True
            }
    ]
 where
  makeSomeTag :: a -> Some (Tag a)
  makeSomeTag c = mkSome (Tag c)
