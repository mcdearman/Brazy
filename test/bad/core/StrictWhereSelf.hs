-- The same in a where.
module Main where

r :: Int -> Int
r n = s
  where
    s :: !Int
    s = s + n

main :: IO ()
main = print (r 5)
