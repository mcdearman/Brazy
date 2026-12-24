{-# LANGUAGE MagicHash #-}
module LazyUnboxedParameter where

import GHC.Exts

-- An Int# is always evaluated, so f has to be !Int# -> Int#.
f :: Int# -> Int#
f x = x +# 1#
