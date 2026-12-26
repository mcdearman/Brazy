-- |
-- Constructors with polymorphic fields used as any function is: unapplied,
-- given fewer arguments than they hold, and given to higher-order
-- functions. Matching inside a field with a context, and a selector of a
-- field with a context in different places in different constructors.
module Main where

data P = P (forall a. a -> a) (forall b. [b] -> Int)

data T = T Int (forall a. a -> a)

data S = S !(forall a. a -> a)

data N = N (forall a. Num a => a)

newtype Id = Id (forall a. a -> a)

newtype Count = Count (forall a. Num a => a)

data G where
  G :: {apply :: forall a. a -> a, size :: forall b. [b] -> Int} -> G

mk :: (forall a. a -> a) -> (forall b. [b] -> Int) -> P
mk = P

part :: (forall b. [b] -> Int) -> P
part = P id

later :: (forall a. a -> a) -> T
later = T 3

use :: P -> Int
use (P f g) = f (g "abc")

nums :: [N]
nums = map N [1, 2]

counts :: [Count]
counts = map Count [3, 4]

total :: N -> (Int, Double)
total (N n) = (n, n)

data Num' = Num' (forall a. Num a => a)

data Shape = Circle {radius :: Int, area :: forall a. Num a => a} | Square {area :: forall a. Num a => a}

main :: IO ()
main = do
  print (case Num' 3 of Num' 3 -> "three"; Num' _ -> "other")
  print (case Num' 4 of Num' 3 -> "three"; Num' _ -> "other")
  print (map (\s -> (area s :: Int, area s :: Double)) [Circle 1 7, Square 9])
  print (use (mk id length), use (part length))
  case later id of T n g -> print (g n, g 'c')
  print (length (map Id [id, id]))
  print (map (\(Id f) -> f 'x') (map Id [id]))
  print (map (\(S f) -> f True) (map S [id, \x -> x]))
  print (map total nums)
  print (map (\(Count c) -> (c :: Int)) counts)
  let g = G id
  print (apply (g length) 'z', size (g length) [(), ()])
  print (map (\(P f g) -> f (g [1, 2, 3])) (zipWith P [id] [length]))
