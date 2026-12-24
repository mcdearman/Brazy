{-# LANGUAGE StructDeclarations #-}
module StructName where

-- Even where struct declarations are on, struct is a keyword only before
-- the name of a type.
struct :: Int -> Int
struct x = x + 1

data Box = Box Int

unbox :: Box -> Int
unbox (Box struct) = struct
