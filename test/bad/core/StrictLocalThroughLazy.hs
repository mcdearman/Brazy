-- A strict local definition that gets back to itself through a lazy one:
-- evaluating a forces b, which is a.
module Main where

main :: IO ()
main =
  print
    ( let a :: !Int
          a = 1 + b
          b :: Int
          b = a
       in 1 :: Int
    )
