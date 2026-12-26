-- A strict local definition is evaluated where its let is entered, so it
-- cannot use itself: x = x is never legal under a strict strategy.
module Main where

main :: IO ()
main =
  print
    ( let x :: !Int
          x = x
       in 1 :: Int
    )
