-- Two strict local definitions that use each other, with no lambda between.
module Main where

main :: IO ()
main =
  print
    ( let a :: !Int
          a = b
          b :: !Int
          b = a
       in 1 :: Int
    )
