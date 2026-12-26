-- A strict local definition may use itself only inside a lambda: inside a
-- lazy field of a constructor is not enough.
module Main where

main :: IO ()
main = print (take 3 xs)
  where
    xs :: ![Int]
    xs = 1 : xs
