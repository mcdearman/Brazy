-- |
-- Syntax printed back as source, such as names and types: a sequence of
-- lexemes, which 'build' turns into text with a space between each two,
-- but after the @%@ of a multiplicity, which is written straight before
-- the multiplicity, as in @a %m -> b@.
module Syntax.Printer (Printed, token, token', build) where

import Data.Text.Lazy.Builder (Builder, fromString)
import Syntax.Lexer (Lexeme (Multiplying), formatLexeme, lex)
import Prelude hiding (lex)

newtype Printed = Printed ([Lexeme] -> [Lexeme])

instance Semigroup Printed where
  Printed left <> Printed right = Printed (left . right)

instance Monoid Printed where
  mempty = Printed id

token :: String -> Printed
token = token' . lex

token' :: Lexeme -> Printed
token' lexeme = Printed (lexeme :)

build :: Printed -> Builder
build (Printed tokens) = go (tokens [])
  where
    go [] = mempty
    go [token] = formatLexeme token
    go (Multiplying : tokens) = formatLexeme Multiplying <> go tokens
    go (token : tokens) = formatLexeme token <> fromString " " <> go tokens
