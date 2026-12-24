{-# LANGUAGE MagicHash, StructDeclarations #-}
module StructTwoConstructors where

import GHC.Exts

struct Shape = Circle Double# | Square Double#
