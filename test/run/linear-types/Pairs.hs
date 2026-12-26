{-# LANGUAGE LinearTypes #-}
-- Linear functions of another module, which the checker knows to be linear
-- from their types.
module Pairs (Pair (..), swap, (&), unpair) where

data Pair a b = Pair a b

swap :: Pair a b %1 -> Pair b a
swap (Pair x y) = Pair y x

-- An operator may be linear too.
infixr 5 &

(&) :: a %1 -> b %1 -> Pair a b
x & y = Pair x y

unpair :: Pair a b %1 -> (a, b)
unpair (Pair x y) = (x, y)
