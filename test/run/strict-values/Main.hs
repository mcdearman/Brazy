-- |
-- What a strict binder holds is a value, so nothing forces it where it is
-- used. A parameter of a function of type !a -> b is bound by value in the
-- function, and a strict local definition is bound to its value where its
-- let is entered. tools/test.sh checks that choose and scaled force nothing.
module Main where

import Control.Exception (ErrorCall (..), evaluate, try)

-- choose calls itself, so it is not put where it is called, and it looks at
-- a on one path only: only its type says that a is a value.
choose :: !Int -> Int -> Int
choose a n = if n == 0 then a else if n > 5 then 0 else choose a (n - 1)

-- The strict local is used only inside the functions map is given.
scaled :: Int -> [Int] -> [Int]
scaled k xs =
  let factor :: !Int
      factor = k * 10
   in if k > 100 then [] else map (\x -> x * factor) xs ++ scaled (k + 1) []

-- Written with fewer arguments than its type gives: the ones the compiler
-- adds are strict, as the type says.
pick :: !Int -> !Int -> Int
pick a b = if a > 0 then a else b

partial :: !Int -> !Int -> Int
partial x = pick x

ignore :: !Int -> Int
ignore _ = 0

main :: IO ()
main = do
  print (choose (length [1, 2, 3]) 4, choose 9 7)
  print (scaled 2 [1, 2, 3])
  print (partial 0 5, partial 2 7)
  result <- try (evaluate (ignore undefined))
  putStrLn $ case result of
    Left (ErrorCall message) -> "ignore: " ++ message
    Right value -> "ignore gave " ++ show value
