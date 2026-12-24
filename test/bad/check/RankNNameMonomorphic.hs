module RankNNameMonomorphic where

both :: (forall a. (Num a) => a) -> (Int, Double)
both n = (n, n)

-- An Int is a number of one type only.
x :: (Int, Double)
x = both (1 :: Int)
