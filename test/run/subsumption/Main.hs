-- |
-- Subsumption, as in practical type inference for arbitrary-rank types: a
-- function may be used where one of a less general type is wanted, and
-- what makes it one is put around it.
module Main where

-- A strict function is not a lazy one, either way round: the types do not
-- match. A lambda is a lazy function that calls the strict one, and the
-- call evaluates what it is given then, and not before.
ignore :: !Int -> Int
ignore _ = 7

add :: !Int -> !Int -> Int
add x y = x + y

strictF :: !Int -> Int
strictF x = x + 1

lazyF :: Int -> Int
lazyF x = x * 2

useStrict :: (!Int -> Int) -> Int
useStrict f = f 21

data Box = Box (Int -> Int)

open :: Box -> Int -> Int
open (Box f) = f

lazily :: Int -> Int -> Int
lazily x y = add x y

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
  print (map (\x -> strictF x) [1, 2, 3])
  print (map (\x -> ignore x) [1, 2])
  print (length (map (\x -> ignore x) [undefined, 1]))
  print (zipWith (\x y -> add x y) [1, 2] [10, 20])
  print (foldr (\x y -> add x y) 0 [1, 2, 3])
  print (useStrict (\x -> lazyF x))
  print (open (Box (\x -> ignore x)) 0)
  print (((\x -> ignore x) . (+ 1)) 3)
  print (lazily 1 2)
  print (higher (\f -> wantsStrict (\x -> f x)))
  print (identities lists)
  print (identities monomorphic)
  putStrLn (showing shows)
  print ((\x -> ignore x) $ 3)
