{-# LANGUAGE MagicHash #-}
module LazyUnboxedLet where

import GHC.Exts

-- A definition with no ! in its type is lazy.
f :: Int -> Int
f x = let y = unboxInt x +# 1# in boxInt y
