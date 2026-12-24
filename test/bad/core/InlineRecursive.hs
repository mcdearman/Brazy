{-# LANGUAGE InlineFunctions #-}
-- An inline function is put where it is used, so it cannot use another
-- inline function that uses it. This is found where Core is made, after
-- checking.
module Main where

inline count, down

count :: Int -> Int
count n = if n == 0 then 0 else down n

down :: Int -> Int
down n = 1 + count (n - 1)

main :: IO ()
main = print (count 3)
