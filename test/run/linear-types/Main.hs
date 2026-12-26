{-# LANGUAGE LinearTypes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE GADTs #-}
-- Linear functions, a %1 -> b, use each linear parameter exactly once. The
-- type checker counts the uses, wherever they are, and compiles the
-- functions as any other.
module Main where

import GHC.Types (Many)
import Pairs (Pair (..), swap, unpair, (&))

identity :: a %1 -> a
identity x = x

-- Each branch uses the parameter once.
choose :: Bool -> a %1 -> a %1 -> Pair a a
choose True x y = Pair x y
choose False x y = Pair y x

-- A case takes a linear value apart, and what it names is linear too.
first :: (a, ()) %1 -> a
first p = case p of
  (x, ()) -> x

-- A linear function of another module is known to be linear.
twice :: Pair a b %1 -> Pair a b
twice p = swap (swap p)

-- A parameter that is a linear function may be given what is linear.
apply :: (a %1 -> b) -> a %1 -> b
apply f x = f x

-- A local function with a linear signature is checked too.
outer :: Int -> Pair Int Int
outer n = inner n
  where
    inner :: Int %1 -> Pair Int Int
    inner m = Pair m 0

-- A conditional uses the parameter once in each branch.
pick :: Bool -> [a] %1 -> [a]
pick b xs = if b then xs else identity xs

-- Constructors and lists are linear in what they hold.
wrap :: a %1 -> [Maybe a]
wrap x = [Just x]

consed :: a %1 -> [a] %1 -> [a]
consed x xs = x : xs

-- Each guarded branch uses the parameter once, and the guards do not.
guarded :: Int -> a %1 -> Pair Int a
guarded n x
  | n > 0 = Pair 1 x
  | otherwise = Pair 0 x

-- A lambda bound to nothing is called once: what it uses is used once.
lambda :: a %1 -> a
lambda x = (\y -> y) x

-- A lambda whose own arrow is linear may use a linear parameter.
curried :: a %1 -> b %1 -> Pair a b
curried = \x -> \y -> Pair x y

-- A local definition used once may use what is linear.
viaLet :: a %1 -> Pair a ()
viaLet x = let y = Pair x () in y

viaWhere :: a %1 -> a
viaWhere x = y
  where
    y = identity x

-- A local function that uses what is linear may be called once.
closure :: a %1 -> Pair a Int
closure x = later 1
  where
    later n = Pair x n

-- A lambda case is linear if its arrow is, and each branch uses what its
-- pattern names once.
maybes :: Maybe a %1 -> [a]
maybes = \case
  Just x -> [x]
  Nothing -> []

-- Operators and sections: an operator's arguments are used as often as it
-- uses them.
paired :: a %1 -> b %1 -> Pair a b
paired x y = x & y

section :: a %1 -> b %1 -> Pair a b
section x y = (x &) y

rightSection :: a %1 -> b %1 -> Pair a b
rightSection x y = (& y) x

-- A class method's signature says it is linear, and each instance is
-- checked against it.
class Swap f where
  swapped :: f a b %1 -> f b a

instance Swap Pair where
  swapped (Pair x y) = Pair y x

-- A record is built and taken apart linearly, every field named.
data Point = Point {px :: Int, py :: Int}

flipped :: Point %1 -> Point
flipped Point {px = x, py = y} = Point {px = y, py = x}

-- A constructor may be given where a function that is not linear is
-- wanted, and so may a linear function.
mapped :: [Maybe Char]
mapped = map Just "ab"

swappedAll :: [Pair Int Char] -> [Pair Char Int]
swappedAll = map swap

-- A parameter of multiplicity Many may be used any number of times.
many :: a %Many -> Pair a a
many x = Pair x x

-- GHC's arrow for a linear function.
lollipop :: a ⊸ a
lollipop x = x

-- A field declared with a plain arrow, where LinearTypes is on, is not
-- linear: what a pattern names of it may be used any number of times.
data Ur a where
  Ur :: a -> Ur a

unrestricted :: Ur a %1 -> (a, a)
unrestricted (Ur x) = (x, x)

-- A strict parameter, and one with a scheme of its own, may be linear.
strictly :: !Int %1 -> Int
strictly n = n

ranked :: (forall b. b -> b) %1 -> (Int, Char)
ranked f = (f 1, 'c')

main :: IO ()
main = do
  print (unpair (swap (Pair 1 'c')))
  print (identity "linear", first (5 :: Int, ()))
  print (unpair (choose False 'x' 'y'))
  print (unpair (twice (Pair True "t")))
  print (apply identity (3 :: Int))
  print (unpair (outer 7))
  print (pick True [1, 2 :: Int], pick False "ab")
  print (wrap 'w', consed 1 [2, 3 :: Int])
  print (unpair (guarded 5 "g"))
  print (lambda 'l', unpair (curried 'c' 'd'))
  print (unpair (viaLet 'v'), viaWhere 'w', unpair (closure 'c'))
  print (maybes (Just 'm'), maybes (Nothing :: Maybe Int))
  print (unpair (paired 'p' 'q'), unpair (section 's' 't'), unpair (rightSection 'r' 'u'))
  print (unpair (swapped (Pair 'a' 'b')))
  case flipped (Point 1 2) of
    Point {px, py} -> print (px, py)
  print (mapped, map unpair (swappedAll [Pair 1 'a']))
  print (unpair (many 'm'), lollipop 'o', unrestricted (Ur 'u'))
  print (strictly 3, ranked id)
