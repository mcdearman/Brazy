-- |
-- Subsumption, as in practical type inference for arbitrary-rank types: a
-- function may be used where one of a less general type is wanted, and
-- what makes it one is put around it.
module Main where

-- A strict function where a lazy one is wanted is made a new function that
-- evaluates what it is given when it is called, and not before.
ignore :: !Int -> Int
ignore _ = 7

add :: !Int -> !Int -> Int
add x y = x + y

-- A lazy function where a strict one is wanted is used as it is.
lazyF :: Int -> Int
lazyF x = x * 2

useStrict :: (!Int -> Int) -> Int
useStrict f = f 21

data Box = Box (Int -> Int)

open :: Box -> Int -> Int
open (Box f) = f

-- Through what a function gives: a function of two arguments, strict in
-- the second, where a lazy one is wanted.
lazily :: Int -> Int -> Int
lazily = add

-- What a function is given, compared the other way round.
higher :: ((Int -> Int) -> Int) -> Int
higher k = k (+ 1)

wantsStrict :: (!Int -> Int) -> Int
wantsStrict f = f 1

-- A function whose parameter has a forall, where a less general parameter
-- is wanted, and the other way round.
lists :: (forall a. [a] -> [a]) -> Int
lists f = length (f [1, 2, 3]) + length (f "ab")

identities :: ((forall a. a -> a) -> Int) -> Int
identities h = h id

monomorphic :: (Int -> Int) -> Int
monomorphic f = f 40

shows :: (forall a. (Show a, Eq a) => a -> String) -> String
shows f = f (1 :: Int) ++ f True

showing :: ((forall a. Show a => a -> String) -> String) -> String
showing h = h show

main :: IO ()
main = do
  print (map ignore [1, 2])
  print (length (map ignore [undefined, 1]))
  print (zipWith add [1, 2] [10, 20])
  print (foldr add 0 [1, 2, 3])
  print (useStrict lazyF)
  print (open (Box ignore) 0)
  print ((ignore . (+ 1)) 3)
  print (lazily 1 2)
  print (higher wantsStrict)
  print (identities lists)
  print (identities monomorphic)
  putStrLn (showing shows)
  print (ignore $ 3)
