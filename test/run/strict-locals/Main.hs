-- |
-- Strict local definitions are evaluated where their let or where is
-- entered, each after the ones it uses, whatever order they are written in.
-- One may use another, or itself, inside a lambda. Strict fields given by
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
