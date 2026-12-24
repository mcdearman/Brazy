module RankNImpredicative where

pair :: (forall a. a -> a) -> (Int, Bool)
pair g = (g 1, g True)

-- A type variable is never a type with a forall of its own.
x :: [(Int, Bool)]
x = map pair []
