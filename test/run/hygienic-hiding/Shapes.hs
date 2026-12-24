module Shapes (Shape (..), size) where

data Shape = Shape Int

size :: Shape -> Int
size (Shape n) = n * n
