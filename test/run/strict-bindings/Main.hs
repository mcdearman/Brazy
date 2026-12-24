-- |
-- Bindings with a strict scheme. At the top of a module the right side is
-- already a value; locally it is evaluated where the let is entered.
module Main where

data S = S !Int Int

s :: !S
s = S 1 (length [1, 2])

n :: !Integer
n = -3

d :: !Double
d = 2.5

c :: !Char
c = 'c'

just :: !(Maybe Int)
just = Just (length [])

pair :: !(Int -> S)
pair = S 2

str :: !String
str = "hi"

main :: IO ()
main = do
  case s of S a b -> print (a + b)
  print n
  print d
  print c
  print just
  case pair 3 of S a b -> print (a, b)
  putStrLn str
  print (let w :: !Int; w = length [1, 2, 3] in w + 1)
  print (let lazy :: Int; lazy = undefined in 5 :: Int)
  let f :: !(Int -> Int)
      f y = y * 2
  print (f 21)
