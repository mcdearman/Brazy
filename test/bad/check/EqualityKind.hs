module Main where

-- The two types of an equality are of one kind.
count :: (a ~ Maybe) => a -> Int
count _ = 1
