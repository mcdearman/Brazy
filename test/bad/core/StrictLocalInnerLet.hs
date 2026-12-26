-- A strict local definition that gets back to itself through a function
-- defined by a let inside its own right-hand side: evaluating a calls f,
-- which uses a.
module Main where

main :: IO ()
main =
  print
    ( let a :: !Int
          a = let f k = a + k in f 0
       in 1 :: Int
    )
