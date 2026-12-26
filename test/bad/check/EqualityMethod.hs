module Main where

-- The class's parameter is said to be a list of Int where the method is
-- used, and a String is not that.
class Collection c where
  summed :: (c ~ [Int]) => c -> Int

instance Collection [a] where
  summed = length

main :: IO ()
main = print (summed "abc")
