{-# LANGUAGE SchemeParameters #-}
module SchemeParametersMissing where

add :: (x :: Int, y :: Int). Int
add = x + y

-- The parameters are given all at once: one of them is not enough.
partial :: Int -> Int
partial = add 1
