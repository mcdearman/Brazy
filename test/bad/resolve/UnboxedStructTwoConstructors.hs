{-# LANGUAGE MagicHash, StructDeclarations #-}
module UnboxedStructTwoConstructors where

import GHC.Exts

struct# Shape = Circle Double# | Square Double#
