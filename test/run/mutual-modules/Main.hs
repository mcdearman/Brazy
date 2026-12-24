module Main where

-- Even and Odd import each other, with no .hs-boot files.
import Even (isEven, evens)
import Odd (isOdd, parity)

main :: IO ()
main = do
  print (map isEven [0, 1, 10, 7 :: Int])
  print (map isOdd [0, 1, 10, 7 :: Int])
  print (take 5 evens)
  print (map parity [2, 3 :: Int])
  -- isEven and isOdd were generalised, so they work at any type of number.
  print (isEven (12 :: Integer), isOdd (5 :: Word))
