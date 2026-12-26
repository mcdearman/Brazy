{-# LANGUAGE MagicHash, StructDeclarations #-}
module StructList where

import GHC.Exts

struct Vec = Vec {vx :: Double#, vy :: Double#}

-- A Vec is its two fields, side by side, and nothing a list can hold.
path :: [Vec]
path = []
