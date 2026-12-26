{-# LANGUAGE MagicHash, StructDeclarations #-}
module UnboxedStructList where

import GHC.Exts

struct# Vec = Vec {vx :: Double#, vy :: Double#}

-- An unboxed Vec is its two fields, side by side, and nothing a list can
-- hold. A list of a struct that is boxed is allowed.
path :: [Vec]
path = []
