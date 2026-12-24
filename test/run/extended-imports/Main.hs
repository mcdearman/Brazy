module Main where

-- Imports may come anywhere in a module, not only at its top.
import Data.Char (toUpper)

shout :: String -> String
shout = map toUpper

import Data.List (sort)

sorted :: [Int]
sorted = sort [3, 1, 2]

main :: IO ()
main = do
  putStrLn (shout "loud")
  print sorted
  print (nub [1, 1, 2, 3, 3 :: Int])

-- An import after everything that uses it.
import Data.List (nub)
