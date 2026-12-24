module Geometry (Point (Point), norm1) where

-- Only the type and its constructor are exported, not the fields x and y.
data Point = Point { x, y :: Int }

norm1 :: Point -> Int
norm1 (Point a b) = abs a + abs b
