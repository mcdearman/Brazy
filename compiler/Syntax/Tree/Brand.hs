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
    -- One constructor whose fields are always evaluated, in one block on
    -- the heap, where a field of an unboxed type is held as its bits, as
    -- the fields of a C struct are. The struct itself is boxed.
    Struct
  | -- |
    --  > struct# T
    --  > ^^^^^^^
    --
    -- A struct that is not boxed: its fields side by side, with no block of
    -- its own, given and given back in registers.
    UnboxedStruct
  deriving (Show)

parse :: Parser Brand
parse = Boxed <$ token "data" <|> Newtype <$ token "newtype"

-- |
-- Whether a type is a struct, boxed or not. Either has one constructor.
isStruct :: Brand -> Bool
isStruct = \case
  Struct -> True
  UnboxedStruct -> True
  _ -> False
