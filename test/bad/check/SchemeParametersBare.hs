{-# LANGUAGE SchemeParameters #-}
module SchemeParametersBare where

add :: (x :: Int, y :: Int). Int
add = x + y

-- Something that takes a scheme's parameters is not a function.
total :: [Int] -> Int
total = foldr add 0
