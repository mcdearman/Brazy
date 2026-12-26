module Main where

-- An instance for a box of anything, which makes what is in it Int.
class Combine f where
  combined :: f -> Int

data Box a = Box a a

instance (a ~ Int) => Combine (Box a) where
  combined (Box x y) = x + y

main :: IO ()
main = print (combined (Box True False))
