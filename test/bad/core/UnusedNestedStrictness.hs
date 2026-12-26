-- A strictness inside another, in a field of a type that nothing uses, is
-- refused when the program is compiled, as it is by --check.
module Main where

data F = F !(forall x. !x)

main :: IO ()
main = print (1 :: Int)
