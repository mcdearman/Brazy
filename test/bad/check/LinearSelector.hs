{-# LANGUAGE LinearTypes #-}
module LinearSelector where

data Point = Point {px :: Int, py :: Int}

-- A selector leaves the other fields.
first :: Point %1 -> Int
first p = px p
