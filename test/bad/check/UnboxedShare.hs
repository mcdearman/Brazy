{-# LANGUAGE MagicHash #-}
module UnboxedShare where

import GHC.Exts

share :: a -> (a, a)
share x = (x, x)

-- The type variable of share is of kind Type, as every one is unless it is
-- said to be of another, and 1# is an Int#.
shared = share 1#
