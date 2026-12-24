{-# LANGUAGE LinearTypes #-}
module LinearTwice where

-- A linear parameter cannot be used twice.
dup :: a %1 -> (a, a)
dup x = (x, x)
