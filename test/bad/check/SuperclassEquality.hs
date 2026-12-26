module Main where

-- A class has one parameter, so its context could only fix it to one type.
class (a ~ Int) => Numeric a where
  value :: a -> Int
