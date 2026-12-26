{-# LANGUAGE LinearTypes #-}
module LinearLambda where

-- A lambda that uses what is linear may be called once, not twice.
later :: a %1 -> (a, a)
later x = let f = \() -> x in (f (), f ())
