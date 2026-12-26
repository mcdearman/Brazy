-- A strict definition of a where that gets back to itself through two
-- functions of the where, the second a lambda held lazily.
module Main where

main :: IO ()
main = print (value 2)

value :: Int -> Int
value n = a
  where
    a :: !Int
    a = g n
    g :: Int -> Int
    g x = h (x + 1)
    h :: Int -> Int
    h = \y -> y + a
