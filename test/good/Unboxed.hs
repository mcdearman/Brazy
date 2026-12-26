{-# LANGUAGE MagicHash, StructDeclarations #-}
module Unboxed where

import GHC.Exts

data Point = Point !Double# !Double#

distance :: Point -> Point -> Double
distance (Point x y) (Point x' y') = boxDouble (sqrtDouble# (dx *## dx +## dy *## dy))
  where
    dx :: !Double#
    dx = x -## x'
    dy :: !Double#
    dy = y -## y'

triangle :: !Int# -> Int#
triangle 0# = 0#
triangle n = n +# triangle (n -# 1#)

-- A type variable is given only types whose values are boxed, so an unboxed
-- value is boxed to go in a list or a tuple.
pairs :: [(Int, Double)]
pairs = [(boxInt (triangle 4#), boxDouble 1.5##)]

origin :: !Int#
origin = 0#

-- A struct's fields are always evaluated, so they need no !. The struct
-- itself is boxed, so it may be lazy.
struct Segment = Segment {start :: Double#, end :: Double#}

span' :: Segment -> Double
span' Segment {start, end} = boxDouble (end -## start)

-- An unboxed struct is a value, and is always evaluated, as its fields are.
struct# Interval = Interval {low :: Double#, high :: Double#}

width :: !Interval -> Double
width Interval {low, high} = boxDouble (high -## low)
