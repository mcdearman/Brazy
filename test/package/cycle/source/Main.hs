module Main where

import Even (evens, isEven)
import Odd (isOdd, odds)

main :: IO ()
main = do
  print (evens, odds)
  print (isEven 100000, isOdd 100000)
