{-# LANGUAGE MagicHash #-}
-- Without StructDeclarations, this defines a function named struct, whose
-- pattern names a constructor that there is none of.
module StructNoExtension where

import GHC.Exts

struct Pair = Pair Int# Int#
