{-# LANGUAGE MagicHash, StructDeclarations #-}
module StructLazyParameter where

import GHC.Exts

struct Vec = Vec {vx :: Double#, vy :: Double#}

-- A struct is a value, so it is always evaluated: this has to be !Vec.
size :: Vec -> Double
size (Vec x y) = boxDouble (x *## x +## y *## y)
