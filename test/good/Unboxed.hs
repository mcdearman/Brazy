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

-- An unboxed value may fill a type variable: it is a value like any other.
pairs :: [(Int, Double)]
pairs = [(boxInt (triangle 4#), boxDouble 1.5##)]

origin :: !Int#
origin = 0#

-- A struct's fields are held unboxed, and need no !.
struct Segment = Segment {start :: Double#, end :: Double#}

span' :: Segment -> Double
span' Segment {start, end} = boxDouble (end -## start)
