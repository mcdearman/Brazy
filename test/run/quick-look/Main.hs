-- |
-- Quick Look impredicativity, and types with a forall of their own where a
-- type goes: after an arrow, and as what a type is given.
module Main where

pair :: (forall a. a -> a) -> (Int, Bool)
pair g = (g 1, g True)

ids :: [forall a. a -> a]
ids = [id, \x -> x]

-- A forall to the right of an arrow.
choose :: Int -> forall a. a -> a
choose _ = id

-- The same type, with the forall in front, and each used as the other.
front :: forall a. Int -> a -> a
front = choose

back :: Int -> forall a. a -> a
back = front

numbers :: [forall a. Num a => a]
numbers = [1, 2, 3]

-- What a type is given may have a forall of its own wherever a type goes,
-- and the type a constructor or a tuple is wanted at says so.
just :: Maybe (forall a. a -> a)
just = Just id

both :: (forall a. a -> a, Int)
both = (id, 3)

use :: Maybe (forall a. a -> a) -> (Int, Bool)
use (Just f) = (f 1, f True)
use Nothing = (0, False)

strictF :: !Int -> Int
strictF x = x + 1

main :: IO ()
main = do
  print (pair $ id)
  print (map pair [])
  print (map pair [id, \x -> x])
  print (length ids)
  print (map (\f -> f 'c') ids)
  print (head ids 3, head ids True)
  print (length (id : ids), length (ids ++ [id]))
  print (choose 1 'c', choose 2 True)
  print (front 1 "front", back 2 "back")
  print (map (\n -> (n :: Int, n :: Double)) numbers)
  print ((\x -> strictF x) $ 3)
  let g = choose 0
  print (g 'x', g False)
  print (use just, use (Just id))
  case both of (f, n) -> print (f n, f 'c')
