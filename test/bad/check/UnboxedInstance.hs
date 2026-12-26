{-# LANGUAGE MagicHash #-}
module UnboxedInstance where

import GHC.Exts

-- A class is of types of kind Type.
size :: !Double# -> String
size x = show x
