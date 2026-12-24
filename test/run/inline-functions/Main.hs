{-# LANGUAGE InlineFunctions #-}
-- An inline function is put where it is used, in every module, and is no
-- definition of the program that runs: the test suite checks that the LLVM
-- of this program defines none of these.
module Main where

import Area (area)

inline square, sumSquares, twice, shown, spread

square :: Int -> Int
square x = x * x

-- An inline function may use another.
sumSquares :: Int -> Int -> Int
sumSquares a b = square a + square b

twice :: (a -> a) -> a -> a
twice f x = f (f x)

-- One that requires something is given the evidence where it is used.
shown :: (Show a) => a -> String
shown x = show x ++ "!"

-- Big enough that it would not be put where it is called otherwise, and
-- would be a definition of its own.
spread :: Int -> [Int]
spread n =
  [ n * 3 + 1,
    n * 5 - 2,
    if even n then n `div` 2 else 3 * n + 1,
    n `mod` 7,
    sum [n, n + 1, n + 2, n + 3],
    product [1 .. n `mod` 5 + 1],
    maximum [n, 10, n * n - 20],
    length (show n) + length (show (n * n))
  ]

main :: IO ()
main = do
  print (square 7, sumSquares 3 4)
  print (twice (+ 1) (5 :: Int))
  -- Given fewer arguments, it is the function, written where it is used.
  print (map square [1, 2, 3])
  putStrLn (shown True)
  putStrLn (shown (42 :: Int))
  print (spread 6)
  print (spread 11)
  print (area 3 4, area 5 6)
