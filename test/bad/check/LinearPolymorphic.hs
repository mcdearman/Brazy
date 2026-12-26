{-# LANGUAGE LinearTypes #-}
module LinearPolymorphic where

-- A function of any multiplicity may be linear, so it uses its parameter
-- once.
twice :: a %m -> (a, a)
twice x = (x, x)
