{-# LANGUAGE MagicHash #-}
module LazyUnboxedField where

import GHC.Exts

data Point = Point Double# Double#
