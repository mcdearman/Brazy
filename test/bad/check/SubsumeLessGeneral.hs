module SubsumeLessGeneral where

lists :: (forall a. [a] -> [a]) -> Int
lists f = length (f [True])

monomorphic :: ((Int -> Int) -> Int) -> Int
monomorphic k = k (+ 1)

-- A function that wants a polymorphic argument is not one that is given
-- a function of one type.
x :: Int
x = monomorphic lists
