{-# LANGUAGE SchemeParameters #-}
module SchemeParametersHeld where

add :: forall a. (Num a, x :: a, y :: a). a
add = x + y

poly :: (forall a. (Num a, x :: a, y :: a). a) -> Int
poly g = g 1 2

-- Where a scheme's parameters are wanted, what is given is a lambda of
-- them, a name of something that takes them, or an if of those: here it is
-- what a function gives.
wrong :: Int
wrong = poly (id add)
