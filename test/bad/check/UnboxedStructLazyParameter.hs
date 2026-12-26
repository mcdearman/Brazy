{-# LANGUAGE MagicHash, StructDeclarations #-}
module UnboxedStructLazyParameter where

import GHC.Exts

struct# Vec = Vec {vx :: Double#, vy :: Double#}

-- An unboxed struct is a value, so it is always evaluated: this has to be
-- !Vec. A struct that is boxed may be lazy.
size :: Vec -> Double
size (Vec x y) = boxDouble (x *## x +## y *## y)
