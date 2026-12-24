module Main where

-- An instance that a deriving clause asks for, for a type whose
-- constructors say what type they make: what each holds is read in the
-- type's parameters where the constructor gives the type its own variable
-- bare, and what that requires is what the instance requires. A parameter
-- that nothing is held of is required to have nothing.

data Unshowable

data Tagged tag a where
  Tagged :: a -> Tagged tag a
  Untagged :: Int -> Tagged tag a
  deriving (Show, Eq, Ord)

-- A parameter that takes a type, with the class required of what it is
-- given.
data Wrap f a where
  Wrap :: f a -> [a] -> Wrap f a
  deriving (Show, Eq)

-- The constructor's variables need not be named as the type's are, nor be
-- in the same order.
data Swap a b where
  Swap :: y -> x -> Swap x y
  deriving (Show)

-- One that settles a parameter: what it holds is in no variable.
data Shape a where
  Circle :: Double -> Shape a
  Square :: Int -> Shape Int
  deriving (Show, Eq)

-- A record, and a type that holds itself.
data Tree a where
  Leaf :: Tree a
  Node :: {left :: Tree a, value :: a, right :: Tree a} -> Tree a
  deriving (Show, Eq)

main :: IO ()
main = do
  print (Tagged 'x' :: Tagged Unshowable Char, Untagged 1 :: Tagged Unshowable Bool)
  print (Tagged 'x' == (Tagged 'x' :: Tagged Unshowable Char), (Untagged 1 :: Tagged Unshowable Char) < Tagged 'a')
  print (Wrap (Just 'x') "y", Wrap [True] [] == Wrap [True] [])
  print (Swap 'x' True)
  print (Circle 1.5 :: Shape Unshowable, Square 2, Square 2 == Square 3)
  print (Node Leaf 'x' (Node Leaf 'y' Leaf), Node Leaf 1 Leaf == Node Leaf (1 :: Int) Leaf)
