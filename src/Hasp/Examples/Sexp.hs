{-# LANGUAGE TemplateHaskell #-}

module Hasp.Examples.Sexp (
  TTag (..),
  token,
  lexerP,
  parseTokens,
  parseSexp,
  countAtoms,
  countAtoms',
) where

import Hasp.Char
import Hasp.Examples.LexStream
import Hasp.Stream
import Hasp.Token (Some, deriveToken, mkSome)
import Hasp.Unstaged

data TTag a where
  LP :: TTag ()
  RP :: TTag ()
  Atom :: TTag String

$(deriveToken ''TTag)

token :: UnstagedGrammar CharTag (Some (Token TTag))
token = fix $ \p ->
  choice
    [ parseTok
    , space *> p
    ]
 where
  parseTok :: UnstagedGrammar CharTag (Some (Token TTag))
  parseTok =
    choice
      [ mkSome (Token LP ()) <$ char '('
      , mkSome (Token RP ()) <$ char ')'
      , mkSome . Token Atom <$> ((:) <$> alpha <*> many alphaNum)
      ]

lexerP :: (Stream s CharTag) => Parser s (Some (Token TTag))
lexerP = makeParser token

parseTokens :: (Stream s CharTag) => s -> SomeToks TTag
parseTokens st = SomeToks (go st)
 where
  go s = case parse lexerP s of
    Nothing -> []
    Just (t, rest) -> t : go rest

parseSexp :: UnstagedGrammar TTag Int
parseSexp = fix $ \p ->
  choice
    [ between (tok LP) (tok RP) (manyFoldLU (+) 0 p)
    , 1 <$ tok Atom
    ]

countAtoms :: (Stream s CharTag) => s -> Maybe Int
countAtoms s = fst <$> parse (makeParser parseSexp) (makeLexStream lexerP s)

countAtoms' :: (Stream s CharTag) => s -> Maybe Int
countAtoms' s = let tokens = parseTokens s in fst <$> parse (makeParser parseSexp) tokens
