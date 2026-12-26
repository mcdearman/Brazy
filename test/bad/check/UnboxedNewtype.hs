{-# LANGUAGE MagicHash #-}
module UnboxedNewtype where

import GHC.Exts

-- A value of a newtype is what it holds, and is of kind Type.
newtype Count = Count Int#
