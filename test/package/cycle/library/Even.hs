module Even (isEven, evens) where

-- These two modules import each other, and each is compiled by itself.
import Odd (isOdd)

isEven :: Int -> Bool
isEven 0 = True
isEven n = isOdd (n - 1)

evens :: [Int]
evens = filter isEven [0 .. 10]
