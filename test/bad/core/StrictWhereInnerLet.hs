-- A strict definition of a where that gets back to itself through a
-- function defined by a let inside its own right-hand side.
module Main where

h :: Int -> Int
h n = a
  where
    a :: !Int
    a = let f k = a + k in f n

main :: IO ()
main = print (h 2)
