-- A strict local definition that gets back to itself through a function
-- defined by a where of its own: evaluating a calls f, which uses a.
module Main where

main :: IO ()
main =
  print
    ( let a :: !Int
          a = f 0
            where
              f k = a + k
       in 1 :: Int
    )
