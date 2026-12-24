module Main where

-- With constructor fields (on by default), the fields of a constructor go
-- with the constructor, so a record can be built, matched and updated with
-- them though they are neither exported nor imported. (A record update names
-- no constructor, so it would still need the fields to be imported.)
import Geometry (Point (Point), norm1)

construct :: Point
construct = Point { x = 1, y = -2 }

flipped :: Point -> Point
flipped Point { x = a, y = b } = Point { y = a, x = b }

coordinates :: Point -> (Int, Int)
coordinates Point { x, y } = (x, y)

-- The names x and y are still free to be used for other things here.
x :: String
x = "x is free"

main :: IO ()
main = do
  print (norm1 construct)
  print (coordinates construct, coordinates (flipped construct))
  putStrLn x
