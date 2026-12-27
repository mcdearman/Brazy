{-# LANGUAGE SchemeParameters #-}
module SchemeParametersMismatch where

f :: (forall a. (Num a, x :: a, y :: a). a) -> Int
f g = g 1 2

h :: (forall a. (Num a, x :: a, y :: Bool). a) -> Int
h g = g 1 True

-- Two schemes that name parameters are the same only if their parameters
-- are: no coercion makes one function of them into another.
both :: [(forall a. (Num a, x :: a, y :: a). a) -> Int]
both = [f, h]
