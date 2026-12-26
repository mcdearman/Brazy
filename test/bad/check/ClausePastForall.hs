-- A clause other than the last that binds a parameter past a forall in its
-- function's type with a pattern there that can fail: were it not to
-- match, the next clause would not be tried.
module Main where

pick :: Bool -> forall a. [a] -> Int
pick True [] = 0
pick _ xs = length xs

main :: IO ()
main = print (pick True "a")
