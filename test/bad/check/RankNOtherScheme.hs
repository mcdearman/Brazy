module RankNOtherScheme where

pair :: (forall a. a -> a) -> (Int, Bool)
pair g = (g 1, g True)

other :: (forall a. a -> [a]) -> (Int, Bool)
other _ = (1, True)

-- The two schemes differ.
x :: Bool -> (forall a. a -> a) -> (Int, Bool)
x b = if b then pair else other
