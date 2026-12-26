-- |
-- A strict parameter holds a value wherever its lambda is, not only at the
-- head of a definition: in a method of an instance, in a class's default,
-- in a lambda given to a function, in a lambda in a let or a where, and in
-- a lambda that a function gives back. Whatever calls such a function
-- evaluates what it gives first, so an argument that is never used is
-- still evaluated, and inside nothing forces the parameter.
-- tools/test.sh checks that the functions here force nothing.
{-# LANGUAGE LambdaCase #-}
module Main where

import Control.Exception (ErrorCall (..), evaluate, try)
import Data.Kind (Lazy, Levity, Strict, Type)
import Debug.Trace (trace)

-- Each function here looks at its strict parameter on one path only, and
-- calls itself, so that it is not put where it is called: only the types
-- say that the parameter is a value.
class Pick a where
  pick :: !Int -> a -> !Int -> Int
  picked :: !Int -> a -> !Int -> Int
  picked a x n = if n == 0 then a else if n > 5 then 0 else picked a x (n - 1)

data Box = Box

instance Pick Box where
  pick a x n = if n == 0 then a + scaled else if n > 5 then 0 else pick a x (n - 1)
    where
      -- A strict local in a method: a value where it is bound.
      scaled :: !Int
      scaled = n * 10

-- A class whose method's parameter is at the class's levity: in the
-- instance at Strict, the default's parameter holds a value.
type Choice :: Levity -> Type
data Choice s = Choice

class Chosen s where
  chosen :: Choice s -> ~!s Int -> !Int -> Int
  chosen c a n = if n == 0 then a else if n > 5 then 0 else chosen c a (n - 1)

instance Chosen Strict

instance Chosen Lazy

-- A lambda given to a function whose parameter is a strict function.
applied :: (!Int -> !Int -> Int) -> Int -> Int -> Int
applied f x n = if n > 50 then 0 else f x n + applied f x (n + 100)

given :: Int -> Int
given k =
  if k > 10
    then applied (\a n -> if n == 0 then a else if n > 5 then 0 else k) k 0
    else given (k + 5)

-- A \case given where a strict function is wanted takes its argument as a
-- value too, and matches it without forcing it.
appliedOnce :: (!Int -> Int) -> Int -> Int -> Int
appliedOnce f x n = if n > 50 then 0 else f x + appliedOnce f x (n + 100)

cased :: Int -> Int
cased k =
  if k > 10
    then appliedOnce (\case 0 -> k; a -> a + 1) k 0
    else cased (k + 5)

-- A lambda in a let and in a where, with a type that says it is strict.
inLet :: Int -> Int
inLet k =
  let local :: !Int -> !Int -> Int
      local = \a n -> if n == 0 then a else if n > 5 then 0 else local a (n - 1)
   in local k 4 + local 2 k

inWhere :: Int -> Int
inWhere k = local k 3 + local 1 k
  where
    local :: !Int -> !Int -> Int
    local = \a n -> if n == 0 then a else if n > 5 then 0 else local a (n - 1)

-- A lambda that a function gives back, from inside an if.
returned :: Int -> !Int -> !Int -> Int
returned m =
  if m > 100
    then \a n -> if n == 0 then a else if n > 5 then 0 else m
    else returned (m + 50)

-- A strict local in a where: a value where it is bound.
whereLocal :: Int -> [Int] -> [Int]
whereLocal k xs = if k > 100 then [] else map (\x -> x * factor) xs ++ whereLocal (k + 1) []
  where
    factor :: !Int
    factor = k * 3

failing :: Int -> IO ()
failing value = do
  result <- try (evaluate value)
  putStrLn $ case result of
    Left (ErrorCall message) -> "evaluated: " ++ message
    Right gave -> "not evaluated, gave " ++ show gave

main :: IO ()
main = do
  print (pick 1 Box 2, pick 4 Box 0, picked 3 Box 1)
  print (chosen (Choice :: Choice Strict) 5 1, chosen (Choice :: Choice Lazy) 6 0)
  print (given 3, cased 3, inLet 3, inWhere 4, returned 1 2 0, whereLocal 2 [1, 2])
  -- What each is given is evaluated though it is not used.
  print (pick (trace "pick's argument" 1) Box 7)
  failing (picked undefined Box 7)
  print (chosen (Choice :: Choice Strict) (trace "chosen's argument" 1) 7)
  print (chosen (Choice :: Choice Lazy) (trace "lazy, so never" 1) 7)
  failing (applied (\_ _ -> 0) undefined 0)
  failing (appliedOnce (\case _ -> 0) undefined 0)
  failing (returned 1 undefined 7)
