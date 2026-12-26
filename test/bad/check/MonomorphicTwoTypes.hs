-- A definition that the monomorphism restriction keeps from being
-- generalized is of one type, which its uses in the module work out: here
-- they disagree.
module MonomorphicTwoTypes where

x = 1 + 2

f :: Int -> Int
f n = n + x

g :: Double -> Double
g n = n + x
