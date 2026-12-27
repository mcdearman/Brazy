{-# LANGUAGE SchemeParameters #-}
module SchemeParametersCurried where

add :: (x :: Int, y :: Int). Int
add = x + y

-- A function of two arguments is not something that takes a scheme's
-- parameters.
twice :: ((x :: Int, y :: Int). Int) -> Int
twice g = g 1 2

curried :: Int -> Int -> Int
curried a b = a + b

wrong :: Int
wrong = twice curried
