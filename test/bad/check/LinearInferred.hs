{-# LANGUAGE LinearTypes #-}
module LinearInferred where

-- A function with no signature that uses its parameter twice is not
-- linear in it.
dup x = (x, x)

linear :: a %1 -> (a, a)
linear = dup
