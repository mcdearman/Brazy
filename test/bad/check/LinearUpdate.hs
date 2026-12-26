{-# LANGUAGE LinearTypes #-}
module LinearUpdate where

data Point = Point {px :: Int, py :: Int}

-- A record update leaves what it does not put in again.
moved :: Point %1 -> Point
moved p = p {px = 0}
