{-# LANGUAGE_HAZY UnorderedRecords #-}

-- |
-- Parser syntax tree for data type brand
module Syntax.Tree.Brand where

import Syntax.Parser (Parser, token, (<|>))

data Brand
  = -- |
    --  > data T
    --  > ^^^^
    Boxed
  | -- |
    --  > newtype T
    --  > ^^^^^^^
    Newtype
  | -- |
    --  > struct T
    --  > ^^^^^^
    --
    -- One constructor whose fields are of unboxed types, held unboxed, as
    -- the fields of a C struct are.
    Struct
  deriving (Show)

parse :: Parser Brand
parse = Boxed <$ token "data" <|> Newtype <$ token "newtype"
