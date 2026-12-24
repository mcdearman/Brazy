module RankNMonomorphic where

pair :: (forall a. a -> a) -> (Int, Bool)
pair g = (g 1, g True)

-- not is a function of one type, not of every type.
x :: (Int, Bool)
x = pair not
