{-# LANGUAGE LinearTypes #-}
-- Multiplicity polymorphism. A multiplicity is One or Many, and nothing
-- else, so it is a Boolean, and the checker works multiplicities out by
-- Boolean unification: One is false, Many true, and the product of two
-- multiplicities, MultMul, is their or.
module Main where

import GHC.Types (MultMul, MultMin)

-- Freddy's example: a function of any multiplicity.
multiplicity :: a %x -> a
multiplicity x = x

-- What is given to g and then to f is used as often as the product of
-- their multiplicities says, in whichever order it is written. GHC 9.12
-- refuses both, and the next two.
compose :: (b %m -> c) -> (a %n -> b) -> a %(MultMul m n) -> c
compose f g x = f (g x)

compose' :: (b %m -> c) -> (a %n -> b) -> a %(MultMul n m) -> c
compose' f g x = f (g x)

-- Each branch uses the parameter at its own multiplicity, and the product
-- is at least each.
either' :: (a %m -> b) -> (a %n -> b) -> Bool -> a %(MultMul m n) -> b
either' f g c x = if c then f x else g x

-- A product of a multiplicity with itself is that multiplicity.
twice :: (a %m -> b) -> a %(MultMul m m) -> b
twice f x = f x

-- A function of the lesser multiplicity may be used where either is
-- wanted.
lesser :: a %(MultMin m n) -> a
lesser x = x

asM :: a %m -> a
asM = lesser

-- With no signature, the multiplicities are worked out, and kept as
-- general as they can be: composed is linear where its arguments are.
composed f g x = f (g x)

linearly :: (b %1 -> c) -> (a %1 -> b) -> a %1 -> c
linearly = composed

-- So are a lambda's, a case's and a local definition's.
inferred :: a %1 -> (a, ())
inferred x = (\y -> case y of z -> let w = z in (w, ())) x

swap :: (a, b) %1 -> (b, a)
swap (x, y) = (y, x)

main :: IO ()
main = do
  print (multiplicity 'c')
  print (compose (+ 1) (* 2) (3 :: Int), compose' (+ 1) (* 2) (3 :: Int))
  print (either' (+ 1) (* 2) False (3 :: Int), twice negate (4 :: Int))
  print (asM 'm', linearly swap swap (1 :: Int, 'x'))
  print (fst (inferred 'i'), composed show (+ 1) (2 :: Int))
