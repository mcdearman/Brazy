{-# LANGUAGE MagicHash #-}
module LazyUnboxedCase where

import GHC.Exts

-- A case binds its name lazily unless it has a bang.
f :: !Int# -> Int#
f x = case x +# 1# of y -> y
