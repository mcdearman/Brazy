{-# LANGUAGE LinearTypes #-}
module LinearRecordPattern where

data Point = Point {px :: Int, py :: Int}

-- A record pattern that leaves a field out does not use it.
first :: Point %1 -> Int
first Point {px = x} = x
