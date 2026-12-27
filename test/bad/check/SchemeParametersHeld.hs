{-# LANGUAGE SchemeParameters #-}
module SchemeParametersHeld where

add, sub :: forall a. (Num a, x :: a, y :: a). a
add = x + y
sub = x - y

poly :: (forall a. (Num a, x :: a, y :: a). a) -> Int
poly g = g 1 2

-- Where the evidence goes with the parameters, what is given is a lambda
-- or a name.
wrong :: Bool -> Int
wrong b = poly (if b then add else sub)
