-- A lazy function is not one that is given its argument evaluated: the
-- types do not match, and a lambda makes one into the other.
module LazyForStrict where

double :: Int -> Int
double x = x * 2

useStrict :: (!Int -> Int) -> Int
useStrict f = f 21

x :: Int
x = useStrict double
