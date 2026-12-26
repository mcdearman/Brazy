module Main where

-- A function that takes any function from a type to itself is not given
-- one that only takes Int: the two schemes are not the same.
apply :: (forall a. a -> a) -> Int
apply f = f 1

main :: IO ()
main = print (apply onlyNumbers)
  where
    onlyNumbers :: (a ~ Int) => a -> a
    onlyNumbers x = x + 1
