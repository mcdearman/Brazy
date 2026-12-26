-- |
-- Strict local definitions are evaluated where their let or where is
-- entered, each after the ones it uses, whatever order they are written in.
-- One that is a lambda, or a function with arguments, may use another, or
-- itself; one that is not may still call functions of its let that use
-- each other, or read lazy values that refer to themselves, as long as
-- none of them gets back to it. Strict fields given by
-- name follow the rule for strict definitions at the top of a module as
-- positional ones do.
module Main where

import Debug.Trace (trace)

data R = R {r :: !Int, q :: Int}

data P = P !Int Int

-- A lazy field may hold anything; a strict one needs a value form.
record :: !R
record = R {q = length [1, 2], r = 1}

positional :: !P
positional = P 3 (length [1])

newtypeRecord :: !N
newtypeRecord = N {unN = 4}

newtype N = N {unN :: Int}

inWhere :: Int -> Int
inWhere n = s
  where
    s :: !Int
    s = trace "s" (t + n)
    t :: !Int
    t = trace "t" (n * 2)

main :: IO ()
main = do
  print (r record, q record)
  case positional of P a b -> print (a, b)
  print (unN newtypeRecord)
  let a :: !Int
      a = trace "a" (b + c)
      b :: !Int
      b = trace "b" (c * 10)
      c :: !Int
      c = trace "c" 1
      -- A function of the let that uses a strict definition of it is
      -- called by another before that one is written.
      d :: !Int
      d = trace "d" (plus 5)
      plus :: Int -> Int
      plus x = x + e
      e :: !Int
      e = trace "e" 100
  print (a, d)
  print (inWhere 5)
  let count :: !(Int -> Int)
      count k = if k == 0 then 0 else 1 + count (k - 1)
  print (count 4)
  -- A strict lambda and a lazy function that call each other, and a strict
  -- value that calls them: the value is not among what they use.
  let isEven :: !(Int -> Bool)
      isEven k = k == 0 || isOdd (k - 1)
      isOdd k = k /= 0 && isEven (k - 1)
      answer :: !Bool
      answer = isEven 10
  print answer
  -- A strict value that calls a recursive function of its let and reads a
  -- lazy list that is made of itself.
  let total :: !Int
      total = go 3 + head ones
      go :: Int -> Int
      go k = if k == 0 then 0 else k + go (k - 1)
      ones = 1 : ones
  print total
  -- A strict value that defines functions of its own, in a let and in a
  -- where, that do not get back to it.
  let doubled :: !Int
      doubled = let twice k = k * 2 in twice 21
      tripled :: !Int
      tripled = thrice doubled
        where
          thrice k = k * 3
  print (doubled, tripled)
