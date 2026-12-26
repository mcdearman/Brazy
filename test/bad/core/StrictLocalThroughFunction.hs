-- A strict local definition that gets back to itself through a function of
-- the same let that it calls: evaluating a calls f, which uses a. That the
-- use is inside f's arguments makes no difference.
module Main where

main :: IO ()
main =
  print
    ( let a :: !Int
          a = f 0
          f :: Int -> Int
          f k = a + k
       in 1 :: Int
    )
